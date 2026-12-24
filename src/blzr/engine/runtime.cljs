(ns blzr.engine.runtime
  "Headless Web Audio core. No re-frame require — every op takes an explicit
   Runtime handle so tests and offline rendering can mount a graph on a
   private OfflineAudioContext without touching a live context."
  (:require
   [blzr.engine.automation :as automation]
   [blzr.engine.catalog :as catalog]
   [blzr.engine.events :as events]
   [blzr.engine.granular :as granular]
   [blzr.engine.midi.controllers :as controllers]
   [blzr.engine.webaudio :as webaudio]
   [clojure.string :as str]
   [lambdaisland.glogi :as log]
   [goog.object :as gobj]))

(defrecord Runtime [ctx nodes aux-nodes node-types node-data buffers edges timelines node-specs worklet-base worklets-ready? master-bus-state])

;; ---- construction -----------------------------------------------------

(defn create-runtime
  "Build a Runtime around an existing context (online, offline, or nil for a
   caller that creates the context lazily and assoc's it as :ctx).
   `:worklet-base` is the URL prefix the worklet modules are served under;
   `:node-specs` is the node-type registry, blzr.engine.catalog/node-specs by
   default."
  ([ctx] (create-runtime ctx {}))
  ([ctx {:keys [worklet-base node-specs]
         :or {worklet-base "/worklets/" node-specs catalog/node-specs}}]
   (map->Runtime {:ctx ctx
                  :nodes (js/Map.)
                  :aux-nodes (js/Map.)
                  :node-types (js/Map.)
                  :node-data (js/Map.)
                  :buffers (js/Map.)
                  :edges (atom #{})
                  :timelines (js/Map.)
                  :node-specs node-specs
                  :worklet-base worklet-base
                  :worklets-ready? false
                  :master-bus-state (atom {:ctx nil :node nil :gain 1.0})
                  :batch-start (atom nil)})))

(defn begin-batch!
  "Opens a batch: every source created until `end-batch!` starts at one
   context time, `lead-s` from now, so a rebuilt graph starts in phase however
   long its construction takes. Returns that start time."
  [{:keys [ctx batch-start]} lead-s]
  (when (and ctx batch-start)
    (reset! batch-start (+ (.-currentTime ctx) lead-s))))

(defn end-batch! [{:keys [batch-start]}]
  (some-> batch-start (reset! nil)))

(defn batch-start
  "The open batch's start time, or nil."
  [{:keys [batch-start]}]
  (some-> batch-start deref))

(defn master-bus
  [{:keys [ctx master-bus-state]}]
  (when (and ctx (not= "closed" (.-state ctx)))
    (let [{bus-ctx :ctx bus-node :node gain :gain} @master-bus-state]
      (if (and bus-node (= ctx bus-ctx))
        bus-node
        (let [bus (.createGain ctx)]
          (set! (.. bus -gain -value) (double (or gain 1.0)))
          (.connect bus (.-destination ctx))
          (swap! master-bus-state assoc :ctx ctx :node bus)
          bus)))))

(defn set-master-gain!
  [{:keys [ctx master-bus-state]} gain]
  (let [g (max 0.0 (min 1.0 (double gain)))]
    (swap! master-bus-state assoc :gain g)
    (let [{bus-ctx :ctx bus-node :node} @master-bus-state]
      (when (and bus-node ctx (= ctx bus-ctx) (not= "closed" (.-state ctx)))
        (let [param (.-gain bus-node)]
          (if (= "running" (.-state ctx))
            (.setTargetAtTime param g (.-currentTime ctx) 0.01)
            (set! (.-value param) g)))))))

(defn- master-bus-node?
  [{:keys [master-bus-state]} node]
  (and master-bus-state (identical? node (:node @master-bus-state))))

(defn create-audio-context []
  (js/AudioContext.))

;; ---- worklets -----------------------------------------------------------

(def worklet-files
  ["mul-processor.js"
   "add-processor.js"
   "noise-processor.js"
   "env-follow-processor.js"
   "granular-processor.js"
   "ladder-processor.js"
   "svf-processor.js"
   "svf-hplp-processor.js"
   "korg35-processor.js"
   "sample-hold-processor.js"
   "slew-processor.js"
   "comparator-processor.js"
   "vco-processor.js"
   "adsr-processor.js"
   "mux-processor.js"
   "lfo-processor.js"
   "fm-op-processor.js"
   "supersaw-processor.js"
   "comb-processor.js"
   "wavefold-processor.js"])

(defn add-worklet-module!
  "Loads one AudioWorklet module into the runtime's context; returns a Promise
   of the runtime. Works on a running context. A processor name can be
   registered only once per context, so a reloaded module needs a new one."
  [{:keys [ctx] :as rt} url]
  (if-let [aw (and ctx (.-audioWorklet ctx))]
    (.then (.addModule aw url) (constantly rt))
    (js/Promise.reject (js/Error. "AudioWorklet API not available"))))

(defn register-worklets!
  "Loads the built-in worklet modules from :worklet-base. Returns a Promise of
   the runtime with :worklets-ready? true."
  [{:keys [worklet-base] :as rt}]
  (.then (js/Promise.all (into-array (map #(add-worklet-module! rt (str worklet-base %)) worklet-files)))
         (fn [_] (assoc rt :worklets-ready? true))))

;; ---- pure node-building helpers ------------------------------------------

(def make-distortion-curve webaudio/make-distortion-curve)
(def generate-impulse-response webaudio/generate-impulse-response)
(def make-glottal-wave webaudio/make-glottal-wave)

(defn- smoothing-tc [node-type param-name]
  (cond
    (= param-name "offset") 0.015
    (and (= node-type :osc) (= param-name "frequency")) 0.005
    (and (= node-type :flt) (= param-name "frequency")) 0.010
    :else 0.020))

(defn- create-legacy-native-node! [ctx spec data]
  (let [factory-method-name (str "create" (or (:native-type spec) "Gain"))
        factory-fn (aget ctx factory-method-name)]
    (if factory-fn
      (let [node (.apply factory-fn ctx (to-array (or (:create-args spec) [])))]
        (when node
          (doseq [[k v] (:params spec)
                  :let [val (get data k (:default v))
                        param-name (name k)]]
            (case (:type v)
              :audio-param (when-let [p (gobj/get node param-name)] (set! (.-value p) val))
              (:enum :bool :number) (gobj/set node param-name val)
              nil))
          (when (exists? (.-start node)) (webaudio/start! node))
          node))
      (do (log/error :audio {:msg "Unknown WebAudio factory" :method factory-method-name})
          nil))))

;; ---- node lifecycle -------------------------------------------------------

(defn- apply-loop!
  "Sets a buffer source's loop from `data`, whose bounds are fractions of the
   buffer's duration. Without a loop or a buffer the bounds are zero."
  [^js source {:keys [loop loopStart loopEnd]}]
  (let [buffer  (.-buffer source)
        seconds (fn [fraction]
                  (if (and loop buffer)
                    (* (max 0 (min 1 fraction)) (.-duration buffer))
                    0))]
    (set! (.-loop source) (boolean loop))
    (set! (.-loopStart source) (seconds (or loopStart 0)))
    (set! (.-loopEnd source) (seconds (or loopEnd 1)))))

(defn- audio-buffer->mono [buffer]
  (let [channels (.-numberOfChannels buffer)
        frames   (.-length buffer)
        mono     (js/Float32Array. frames)]
    (if (= 1 channels)
      (.set mono (.getChannelData buffer 0))
      (let [scale (/ 1.0 channels)]
        (dotimes [ch channels]
          (let [src (.getChannelData buffer ch)]
            (dotimes [i frames]
              (aset mono i (+ (aget mono i) (* scale (aget src i)))))))))
    mono))

(defn- buffer-key
  "Voices of one node share its sample, so a voice added later finds it."
  [id]
  (str/replace id #"#\d+$" ""))

(defn- attach-input!
  "Connects the input device `data` names to the gain node standing in for `id`,
   unless that node is gone by the time the device opens."
  [{:keys [ctx nodes aux-nodes]} id data]
  (let [gain (.get nodes id)]
    (.set aux-nodes id {:opening? true})
    (-> (webaudio/resolve-media-stream (:mediaStream data))
        (.then (fn [stream]
                 (js/setTimeout
                  (fn []
                    (if (= gain (.get nodes id))
                      (try
                        (let [source (js/MediaStreamAudioSourceNode. ctx #js {:mediaStream stream})]
                          (.connect source gain)
                          (.set aux-nodes id {:stream stream :source source})
                          (when (#{"suspended" "interrupted"} (.-state ctx))
                            (some-> (.resume ctx) (.catch (fn [_]))))
                          (log/info :audio {:msg "Audio input active" :id id :device (:mediaStream data)}))
                        (catch js/Error err
                          (doseq [track (.getTracks stream)] (.stop track))
                          (log/error :audio {:msg "Audio input attach failed" :id id :err err})))
                      (doseq [track (.getTracks stream)]
                        (.stop track))))
                  0)))
        (.catch (fn [err]
                  (when (= gain (.get nodes id))
                    (.delete aux-nodes id))
                  (log/error :audio {:msg "Audio input access denied" :err err}))))
    (log/info :audio {:msg "Created Audio Input Node (waiting for permission)" :id id})))

(defn- attach-deferred-inputs! [{:keys [aux-nodes node-types node-data] :as rt}]
  (.forEach node-types
            (fn [type id]
              (when (and (= :in type) (not (.has aux-nodes id)))
                (attach-input! rt id (.get node-data id))))))

(defn- constant-source [ctx value]
  (let [source (.createConstantSource ctx)]
    (set! (.. source -offset -value) value)
    (webaudio/start! source)
    source))

(defn- controller-rest-values [data]
  (into {} (map (juxt :handle :min)) (controllers/further data)))

(defn create-node!
  "Creates the Web Audio node for {:keys [id type data]} from its spec. A
   source starts at `start-at`, by default the open batch's start time."
  [{:keys [ctx nodes aux-nodes node-types node-data buffers node-specs] :as rt} {:keys [id type data defer-stream? start-at]}]
  (binding [webaudio/*start-at* (or start-at (batch-start rt))]
    (let [spec (get node-specs type)
          cached-buf (when (and buffers (#{:sampler :granular} type) (not (:buffer data)))
                       (.get buffers (buffer-key id)))
          data (cond-> (or data {})
                 cached-buf (assoc :buffer cached-buf))]
      (.set node-types id type)
      (.set node-data id data)

      (cond
        (= type :out)
        (do
          (.set nodes id (master-bus rt))
          (log/info :audio {:msg "Registered Output Node" :id id}))

        (= :midi-cv (:category spec))
        (let [div-mult (case (or (:division data) "1/4")
                         "1/1"   0.25
                         "1/2"   0.5
                         "1/2T"  0.75
                         "1/4"   1.0
                         "1/4T"  1.5
                         "1/8"   2.0
                         "1/8T"  3.0
                         "1/16"  4.0
                         "1/16T" 6.0
                         1.0)
              init-val (case type
                         :clock   (* (/ (double (or (:bpm data) 120)) 60.0) div-mult)
                         :midi-cc (or (:min data) 0)
                         0)
              aux-vals (if (= :midi-cc type)
                         (controller-rest-values data)
                         (zipmap (rest (:cv-outputs spec)) (repeat 0)))]
          (.set nodes id (constant-source ctx init-val))
          (when (seq aux-vals)
            (.set aux-nodes id (update-vals aux-vals #(constant-source ctx %))))
          (log/info :audio {:msg "Created MIDI CV Node" :id id :type type}))

        (= type :in)
        (let [gain (.createGain ctx)]
          (set! (.. gain -gain -value) 1.0)
          (set! (.-channelInterpretation gain) "discrete")
          (.set nodes id gain)
          (if defer-stream?
            (log/info :audio {:msg "Created Audio Input Node (deferred until user gesture)" :id id})
            (attach-input! rt id data)))

        (= type :media)
        (let [gain (.createGain ctx)]
          (set! (.. gain -gain -value) 1.0)
          (.set nodes id gain)
          (when-let [media-input (:mediaElement data)]
            (try
              (let [el (webaudio/resolve-value "HTMLMediaElement" media-input ctx)]
                (when (and el (exists? js/HTMLMediaElement) (instance? js/HTMLMediaElement el))
                  (set! (.-loop el) (boolean (:loop data)))
                  (set! (.-playbackRate el) (double (or (:playbackRate data) 1.0)))
                  (when (some? (.-preservesPitch el))
                    (set! (.-preservesPitch el)
                          (if (contains? data :preservesPitch) (boolean (:preservesPitch data)) true)))
                  (let [source (js/MediaElementAudioSourceNode. ctx #js {:mediaElement el})]
                    (.connect source gain)
                    (.set aux-nodes id {:element el :source source})
                    (when (not= false (:playing? data))
                      (when-let [p (.play el)]
                        (.catch p (fn [err]
                                    (log/warn :audio {:msg "Media playback failed" :id id :err err}))))))))
              (catch js/Error e
                (log/error :audio {:msg "Media element create failed" :id id :err e}))))
          (log/info :audio {:msg "Created Media Node" :id id}))

        (:worklet-name spec)
        (try
          (let [proc-opts (when-let [ks (seq (:processor-options spec))]
                            (into {} (map (fn [k] [k (get data k (get-in spec [:params k :default]))])) ks))
                opts (cond-> (or (:worklet-options spec) {})
                       proc-opts (assoc :processorOptions proc-opts))
                n (js/AudioWorkletNode. ctx (:worklet-name spec) (clj->js opts))]
            (doseq [[k v] (:params spec)]
              (let [val (get data k (:default v))
                    p (.get (.-parameters n) (name k))]
                (when p
                  (set! (.-value p)
                        (if (number? val)
                          (js/Math.max (.-minValue p) (js/Math.min (.-maxValue p) val))
                          val)))))
            (when (and (= type :granular) (:buffer data))
              (granular/load-sample! n (audio-buffer->mono (:buffer data)) (.-length (:buffer data))))
            (.set nodes id n)
            (log/info :audio {:msg "Created Operator Node" :type type}))
          (catch js/Error e
            (log/error :audio {:msg "Worklet create failed" :err e})))

        (= type :scope)
        (let [cat-node  (catalog/node :scope)
              out-gain  (.createGain ctx)
              sink-gain (.createGain ctx)
              ch0       (webaudio/create! ctx cat-node data)]
          (set! (.-value (.-gain out-gain)) 1.0)
          (set! (.-value (.-gain sink-gain)) 0.0)
          (.connect sink-gain (.-destination ctx))
          (.connect ch0 out-gain)
          (.connect ch0 sink-gain)
          (.set nodes id out-gain)
          (.set aux-nodes id {:audio-in ch0
                              :channels [ch0]
                              :out-gain out-gain
                              :sink-gain sink-gain
                              :data data})
          (log/info :audio {:msg "Created Multi-Channel Scope Node" :id id}))

        (and spec (:interface (catalog/node type)))
        (let [node (webaudio/create! ctx (catalog/node type) data)]
          (when (= :sampler type)
            (apply-loop! node data))
          (.set nodes id node)
          (log/info :audio {:msg "Created Generic Node" :type type}))

        spec
        (when-let [node (create-legacy-native-node! ctx spec data)]
          (.set nodes id node)
          (log/info :audio {:msg "Created Generic Node" :type type}))

        :else
        (log/error :audio {:msg "No spec found for node type" :type type})))))

(defn get-audio-param [node param-name]
  (let [prop (when node (gobj/get node param-name))
        worklet-param (when (and node (exists? (.-parameters node)))
                        (.get (.-parameters node) param-name))]
    (or (when (instance? js/AudioParam prop) prop)
        (when (instance? js/AudioParam worklet-param) worklet-param))))

(defn- timeline-key [id param]
  (str id ":" (name param)))

(defn- delete-node-timelines! [timelines id]
  (let [prefix (str id ":")]
    (doseq [k (js/Array.from (.keys timelines))
            :when (.startsWith k prefix)]
      (.delete timelines k))))

(defn- replay-calls! [param calls]
  (doseq [[m & args] calls]
    (.apply (aget param (name m))
            param
            (to-array (map #(if (vector? %) (js/Float32Array. (clj->js %)) %) args)))))

(defn param-timeline
  "Returns the pure automation timeline mirror for node `id`'s `param`, or nil."
  [{:keys [timelines]} id param]
  (.get timelines (timeline-key id param)))

(defn param-value-at
  "Evaluates node `id`'s `param` at time `t` using its timeline mirror, falling
   back to the AudioParam's current intrinsic value."
  [{:keys [nodes] :as rt} id param t]
  (if-let [tl (param-timeline rt id param)]
    (automation/value-at tl t)
    (when-let [p (get-audio-param (.get nodes id) (name param))]
      (.-value p))))

(defn write-automation!
  "Writes a relative automation `program` to node `id`'s `param` at `at`
   (defaulting to `ctx.currentTime`). Holds the param's timeline at `at`, pins
   the held value, inserts the shifted calls, replays them on the AudioParam,
   prunes past events, and returns the updated timeline."
  [{:keys [ctx nodes timelines]} {:keys [id param program at time->sec]
                                  :or {time->sec identity}}]
  (when-let [p (get-audio-param (.get nodes id) (name param))]
    (let [t    (if (some? at) (double at) (.-currentTime ctx))
          tk   (timeline-key id param)
          tl   (or (.get timelines tk) (automation/timeline (.-value p)))
          abs  (automation/shift t time->sec program)
          res  (automation/write tl t abs {:cancel-and-hold? (fn? (gobj/get p "cancelAndHoldAtTime"))})
          next (automation/prune (:timeline res) t)]
      (replay-calls! p (:calls res))
      (.set timelines tk next)
      next)))

(defn trigger-param!
  "Triggers an automation program (either a vector of calls or `{:on ... :off ...}`)
   on node `id`'s `param`."
  [rt {:keys [program] :as opts}]
  (let [calls (if (map? program) (:on program) program)]
    (when (seq calls)
      (write-automation! rt (assoc opts :program calls)))))

(defn release-param!
  "Releases a gated automation program (`{:on ... :off ...}` or a vector of calls)
   on node `id`'s `param`."
  [rt {:keys [program] :as opts}]
  (let [calls (if (map? program) (:off program) program)]
    (when (seq calls)
      (write-automation! rt (assoc opts :program calls)))))

(defn set-automation!
  [{:keys [node-data]} {:keys [id param env]}]
  (let [old-data (or (.get node-data id) {})
        new-data (if (some? env)
                   (assoc-in old-data [:automations param] env)
                   (update old-data :automations dissoc param))]
    (.set node-data id new-data)))

(declare rebuild-node! stop-and-disconnect!)

(defn- sync-controllers!
  "Gives a MIDI CC node one source per controller in `data`, keeping those it
   has."
  [{:keys [ctx aux-nodes]} id data]
  (let [wanted  (controller-rest-values data)
        current (.get aux-nodes id)]
    (doseq [[handle source] current
            :when (not (contains? wanted handle))]
      (stop-and-disconnect! source))
    (.set aux-nodes id (into {}
                             (map (fn [[handle value]]
                                    [handle (or (get current handle) (constant-source ctx value))]))
                             wanted))))

(defn set-param!
  [{:keys [ctx nodes aux-nodes node-types node-data buffers node-specs] :as rt} {:keys [id param value at]}]
  (let [node (.get nodes id)
        node-type (.get node-types id)
        processor-option? (set (:processor-options (get node-specs node-type)))
        cat-node (catalog/node node-type)]
    (when node
      (let [old-data (or (.get node-data id) {})
            new-data (assoc old-data param value)
            param-name (name param)]
        (when (and buffers (= param :buffer) (some? value))
          (.set buffers (buffer-key id) value))
        (.set node-data id new-data)
        (cond
          (and (= :midi-cc node-type) (= :controls param))
          (sync-controllers! rt id new-data)

          (processor-option? param)
          (.postMessage (.-port node) (clj->js {param value}))

          (and (= :sampler node-type) (#{:loop :loopStart :loopEnd} param))
          (apply-loop! node new-data)

          (get-audio-param node param-name)
          (write-automation! rt {:id id
                                 :param param
                                 :at at
                                 :program [[:setTargetAtTime value 0 (smoothing-tc node-type param-name)]]})

          (and (= node-type :media) (#{:loop :playbackRate :preservesPitch} param))
          (when-let [el (:element (.get aux-nodes id))]
            (case param
              :loop           (set! (.-loop el) (boolean value))
              :playbackRate   (set! (.-playbackRate el) (double value))
              :preservesPitch (when (some? (.-preservesPitch el))
                                (set! (.-preservesPitch el) (boolean value)))))

          (and (= node-type :scope) (:interface cat-node))
          (let [chs (or (:channels (.get aux-nodes id)) [node])]
            (doseq [ch chs]
              (webaudio/write! ctx ch cat-node param value)))

          (:interface cat-node)
          (when (= ::webaudio/rebuild (webaudio/write! ctx node cat-node param value))
            (rebuild-node! rt id new-data old-data))

          :else
          (gobj/set node param-name value))))))

(defn schedule-param-ramp!
  [rt {:keys [id param schedule]}]
  (when (seq schedule)
    (let [[first-entry & rest-entries] schedule
          t0 (:at first-entry)
          program (into [[:setValueAtTime (:value first-entry) 0]]
                        (map (fn [{:keys [value at]}]
                               [:linearRampToValueAtTime value (max 0 (- at t0))]))
                        rest-entries)]
      (write-automation! rt {:id id :param param :at t0 :program program}))))

(defn load-sample!
  [{:keys [ctx node-data buffers] :as rt} {:keys [id file]}]
  (let [reader (js/FileReader.)]
    (set! (.-onload reader)
          (fn [e]
            (-> (.decodeAudioData ctx (.. e -target -result))
                (.then (fn [buffer]
                         (when buffers (.set buffers (buffer-key id) buffer))
                         (let [data (assoc (or (.get node-data id) {}) :buffer buffer)]
                           (rebuild-node! rt id data)
                           (log/info :audio {:msg "Sample loaded and playing" :id id}))))
                (.catch (fn [err]
                          (log/error :audio {:msg "Sample decode failed" :err err}))))))
    (.readAsArrayBuffer reader file)))

(defn load-granular-sample!
  [{:keys [ctx nodes node-data buffers]} {:keys [id file]}]
  (when-let [node (.get nodes id)]
    (let [reader (js/FileReader.)]
      (set! (.-onload reader)
            (fn [e]
              (-> (.decodeAudioData ctx (.. e -target -result))
                  (.then (fn [buffer]
                           (let [mono (audio-buffer->mono buffer)
                                 frames (.-length buffer)]
                             (when buffers (.set buffers (buffer-key id) buffer))
                             (.set node-data id (assoc (or (.get node-data id) {}) :buffer buffer))
                             (granular/load-sample! node mono frames)
                             (log/info :audio {:msg "Granular sample loaded" :id id :frames frames}))))
                  (.catch (fn [err]
                            (log/error :audio {:msg "Granular sample decode failed" :err err}))))))
      (.readAsArrayBuffer reader file))))

(defn toggle-media!
  [{:keys [aux-nodes node-data]} {:keys [id]}]
  (when-let [el (:element (.get aux-nodes id))]
    (if (.-paused el)
      (do
        (.set node-data id (assoc (or (.get node-data id) {}) :playing? true))
        (when-let [p (.play el)]
          (.catch p (fn [err]
                      (log/warn :audio {:msg "Media playback failed" :id id :err err})))))
      (do
        (.set node-data id (assoc (or (.get node-data id) {}) :playing? false))
        (.pause el)))))

(defn- stop-and-disconnect! [node]
  (when node
    (try
      (when-let [port (.-port node)]
        (.postMessage port #js {:stop true}))
      (when (exists? (.-stop node)) (.stop node))
      (when (exists? (.-disconnect node)) (.disconnect node))
      (catch js/Error _))))

(defn destroy-node!
  [{:keys [nodes aux-nodes node-types node-data edges timelines node-specs] :as rt} id]
  (when-let [node (.get nodes id)]
    (when-not (master-bus-node? rt node)
      (stop-and-disconnect! node))
    (.delete nodes id))

  (when-let [aux (.get aux-nodes id)]
    (let [node-type (.get node-types id)
          spec (get node-specs node-type)]
      (cond
        (= :scope node-type)
        (do (doseq [ch (:channels aux)] (stop-and-disconnect! ch))
            (stop-and-disconnect! (:sink-gain aux)))

        (= :midi-cv (:category spec))
        (doseq [[_ cs] aux] (stop-and-disconnect! cs))

        :else
        (do (stop-and-disconnect! (:source aux))
            (when-let [stream (:stream aux)]
              (doseq [track (.getTracks stream)]
                (.stop track)))
            (when-let [el (:element aux)]
              (.pause el)
              (.removeAttribute el "src")
              (.load el)))))
    (.delete aux-nodes id))

  (.delete node-types id)
  (.delete node-data id)
  (swap! edges (fn [es] (into #{} (remove #(or (= id (:source-id %)) (= id (:target-id %)))) es)))
  (delete-node-timelines! timelines id)
  (log/info :audio {:msg "Destroyed Node" :id id}))

(defn resolve-source-node
  [{:keys [nodes aux-nodes node-types node-specs]} source-id source-handle target-handle]
  (let [aux (.get aux-nodes source-id)
        src-type (.get node-types source-id)
        spec (get node-specs src-type)
        midi-cv? (= :midi-cv (:category spec))
        normalized-source-handle (when (and source-handle (not= source-handle ""))
                                   source-handle)
        effective-handle
        (if midi-cv?
          (let [cv-set (set (:cv-outputs spec))
                explicit (keyword normalized-source-handle)]
            (cond
              (and normalized-source-handle
                   (not (case normalized-source-handle ("audio-out" "out") normalized-source-handle nil))
                   (or (cv-set explicit) (catalog/cv-output? (catalog/node src-type) explicit)))
              explicit

              :else
              (or (get (:handle-inference spec) target-handle)
                  (first (:cv-outputs spec)))))
          (keyword normalized-source-handle))
        aux-node (when (and effective-handle aux)
                   (get aux effective-handle))]
    (or aux-node (.get nodes source-id))))

(defn- scope-handle-index [k]
  (if (= k :audio-in)
    1
    (or (when-let [[_ n] (re-matches #"in-(\d+)" (name k))]
          (js/parseInt n 10))
        999)))

(defn- ensure-scope-channel!
  [{:keys [ctx aux-nodes]} target-id handle-kw]
  (when-let [aux (.get aux-nodes target-id)]
    (or (get aux handle-kw)
        (when-let [out-gain (:out-gain aux)]
          (let [cat-node (catalog/node :scope)
                ch       (webaudio/create! ctx cat-node (:data aux))
                _        (.connect ch out-gain)
                _        (when-let [sink (:sink-gain aux)]
                           (.connect ch sink))
                next-aux (assoc aux handle-kw ch)
                handles  (->> (keys next-aux)
                              (remove #{:channels :out-gain :sink-gain :data})
                              (sort-by scope-handle-index))
                channels (mapv #(get next-aux %) handles)]
            (.set aux-nodes target-id (assoc next-aux :channels channels))
            ch)))))

(defn scope-analysers
  [{:keys [nodes aux-nodes]} id]
  (or (:channels (.get aux-nodes id))
      (when-let [n (.get nodes id)] [n])))

(defn set-scope-muted!
  [{:keys [aux-nodes]} id muted?]
  (when-let [out-gain (:out-gain (.get aux-nodes id))]
    (set! (.-value (.-gain out-gain)) (if muted? 0.0 1.0))))

(defn- resolve-target-node
  ([rt target-id target-handle]
   (resolve-target-node rt target-id target-handle false))
  ([{:keys [nodes aux-nodes node-types] :as rt} target-id target-handle create-scope-ch?]
   (let [aux (.get aux-nodes target-id)
         k   (keyword (or (when (and target-handle (not= target-handle "")) target-handle)
                          "audio-in"))]
     (cond
       (and aux (get aux k))
       {:node (get aux k) :aux? true}

       (and create-scope-ch? (= :scope (.get node-types target-id)))
       (if-let [ch (ensure-scope-channel! rt target-id k)]
         {:node ch :aux? true}
         {:node (.get nodes target-id) :aux? false})

       :else
       {:node (.get nodes target-id) :aux? false}))))

(defn- handle->index [indices handle]
  (when handle
    (let [k (keyword handle)]
      (or (get indices k)
          (when-let [[_ n] (re-matches #"(?:in|out)-(\d+)" (name k))]
            (js/parseInt n 10))))))

(defn- edge-record [{:keys [source-id target-id source-handle target-handle]}]
  {:source-id source-id
   :target-id target-id
   :source-handle source-handle
   :target-handle target-handle})

(defn- sync-active-outputs!
  [{:keys [nodes node-types edges node-specs]} source-id]
  (let [src-type (.get node-types source-id)
        src-spec (get node-specs src-type)]
    (when (and (:worklet-name src-spec) (> (count (:outputs src-spec)) 1))
      (when-let [node (.get nodes source-id)]
        (when-let [port (.-port node)]
          (let [idx-map (:output-indices src-spec)
                mask (reduce (fn [m {:keys [source-handle]}]
                               (let [idx (or (handle->index idx-map source-handle) 0)]
                                 (bit-or m (bit-shift-left 1 idx))))
                             0
                             (filter #(= source-id (:source-id %)) @edges))]
            (.postMessage port #js {:activeOutputs mask})))))))

(defn connect!
  [{:keys [node-types edges node-specs] :as rt} {:keys [source-id target-id source-handle target-handle] :as edge}]
  (let [tgt-type (.get node-types target-id)]
    (if (and tgt-type (events/event-edge? node-specs tgt-type target-handle))
      (do
        (swap! edges conj (edge-record edge))
        (log/info :audio {:msg "Connected Event"
                          :from source-id :to target-id :handle target-handle}))
      (let [src (resolve-source-node rt source-id source-handle target-handle)
            {tgt :node aux-tgt? :aux?} (resolve-target-node rt target-id target-handle true)]
        (if (and src tgt)
          (try
            (let [handle-name (name (or target-handle "audio-in"))
                  prop (when-not aux-tgt? (gobj/get tgt handle-name))
                  worklet-param (when (and (not aux-tgt?) (exists? (.-parameters tgt)))
                                  (.get (.-parameters tgt) handle-name))
                  target-param (or prop worklet-param)

                  src-type (.get node-types source-id)
                  src-spec (get node-specs src-type)
                  tgt-spec (get node-specs tgt-type)
                  output-idx (when src-spec
                               (handle->index (:output-indices src-spec) source-handle))
                  input-idx (when (and (not aux-tgt?) tgt-spec)
                              (handle->index (:input-indices tgt-spec) target-handle))]

              (cond
                (instance? js/AudioParam target-param)
                (do
                  (if output-idx
                    (.connect src target-param output-idx)
                    (.connect src target-param))
                  (log/info :audio {:msg "Connected Modulation"
                                    :from source-id :to target-id :param handle-name}))

                (or output-idx input-idx)
                (do
                  (.connect src tgt (or output-idx 0) (or input-idx 0))
                  (log/info :audio {:msg "Connected Indexed"
                                    :from source-id :to target-id
                                    :out-idx output-idx :in-idx input-idx}))

                :else
                (do
                  (.connect src tgt)
                  (log/info :audio {:msg "Connected Audio"
                                    :from source-id :to target-id :input handle-name})))
              (swap! edges conj (edge-record edge))
              (sync-active-outputs! rt source-id))

            (catch js/Error e
              (log/error :audio {:msg "Connection Failed" :error e})))

          (log/warn :audio {:msg "Missing nodes for connection"}))))))

(defn disconnect!
  [{:keys [node-types edges node-specs] :as rt} {:keys [source-id target-id source-handle target-handle] :as edge}]
  (let [tgt-type (.get node-types target-id)]
    (swap! edges disj (edge-record edge))
    (sync-active-outputs! rt source-id)
    (when-not (and tgt-type (events/event-edge? node-specs tgt-type target-handle))
      (let [src (resolve-source-node rt source-id source-handle target-handle)
            {tgt :node aux-tgt? :aux?} (resolve-target-node rt target-id target-handle)]
        (when (and src tgt)
          (try
            (let [handle-name (name (or target-handle "audio-in"))
                  target-param (when-not aux-tgt? (get-audio-param tgt handle-name))
                  src-spec (get node-specs (.get node-types source-id))
                  tgt-spec (get node-specs tgt-type)
                  output-idx (when src-spec
                               (handle->index (:output-indices src-spec) source-handle))
                  input-idx (when (and (not aux-tgt?) tgt-spec)
                              (handle->index (:input-indices tgt-spec) target-handle))]

              (cond
                target-param
                (if output-idx
                  (.disconnect src target-param output-idx)
                  (.disconnect src target-param))

                (or output-idx input-idx)
                (.disconnect src tgt (or output-idx 0) (or input-idx 0))

                :else
                (.disconnect src tgt)))

            (log/info :audio {:msg "Disconnected" :src source-id :tgt target-id})
            (catch js/Error e
              (log/warn :audio {:msg "Disconnect warning" :exception e}))))))))

(defn- js-map->clj [m]
  (let [acc (volatile! (transient {}))]
    (.forEach m (fn [v k] (vswap! acc assoc! k v)))
    (persistent! @acc)))

(defn- incident-edges [{:keys [edges]} id]
  (filterv #(or (= id (:source-id %)) (= id (:target-id %))) @edges))

(defn rebuild-node!
  "Rebuilds node `id` in place with `new-data`, reconnecting every incident edge.
   Falls back to `fallback-data` if constructing the replacement throws."
  ([rt id new-data] (rebuild-node! rt id new-data nil))
  ([{:keys [node-types] :as rt} id new-data fallback-data]
   (when-let [node-type (.get node-types id)]
     (let [incident (incident-edges rt id)]
       (doseq [e incident :when (= id (:target-id e))]
         (disconnect! rt e))
       (destroy-node! rt id)
       (try
         (create-node! rt {:id id :type node-type :data new-data})
         (catch js/Error e
           (log/error :audio {:msg "Rebuild failed; restoring previous node" :id id :err e})
           (when fallback-data
             (create-node! rt {:id id :type node-type :data fallback-data}))))
       (doseq [e incident]
         (connect! rt e))))))

(defn- disconnect-param-inputs! [rt node edges]
  (doseq [{:keys [source-id source-handle target-handle]} edges
          :let [param (get-audio-param node (name target-handle))
                src   (resolve-source-node rt source-id source-handle target-handle)]
          :when (and param src)]
    (try (.disconnect src param)
         (catch js/Error _))))

(def ^:private finished-sources
  "A source that has played to its end fires no further event when stopped."
  (js/WeakSet.))

(defn- hand-over-sample!
  "Starts a fresh source at `at` and stops the sounding one there. Both stay
   connected until then, so hits can be scheduled ahead."
  [{:keys [nodes node-types timelines] :as rt} id data at]
  (let [sounding (.get nodes id)
        incident (incident-edges rt id)
        retire!  (fn []
                   (.disconnect sounding)
                   (disconnect-param-inputs! rt sounding (filter #(= id (:target-id %)) incident)))]
    (delete-node-timelines! timelines id)
    (create-node! rt {:id id :type (.get node-types id) :data data :start-at at})
    (doseq [e incident] (connect! rt e))
    (let [fresh (.get nodes id)]
      (set! (.-onended fresh) #(.add finished-sources fresh)))
    (if (.has finished-sources sounding)
      (retire!)
      (do (set! (.-onended sounding) retire!)
          (.stop sounding at)))))

(defn play-sample!
  "Plays the sample of `id` from its start, now or at context time `at`."
  [{:keys [node-data] :as rt} {:keys [id at]}]
  (when-let [data (.get node-data id)]
    (when (:buffer data)
      (if (some? at)
        (hand-over-sample! rt id data at)
        (rebuild-node! rt id data))
      (log/info :audio {:msg "Sample retriggered" :id id}))))

(defn emit-event!
  [{:keys [edges node-specs node-types node-data] :as rt} event]
  (let [actions (events/route-event @edges
                                    node-specs
                                    (js-map->clj node-types)
                                    (js-map->clj node-data)
                                    event)]
    (doseq [{:keys [action id param env at velocity]} actions]
      (case action
        :play-sample
        (play-sample! rt {:id id :at at})

        :trigger-param
        (trigger-param! rt (cond-> {:id id :param param :program (automation/adsr-program env (or velocity 1))}
                             (some? at) (assoc :at at)))

        :release-param
        (release-param! rt (cond-> {:id id :param param :program (automation/adsr-program env)}
                             (some? at) (assoc :at at)))

        nil))
    actions))

;; ---- whole-graph ops -------------------------------------------------

(defn has-node? [{:keys [nodes]} id] (.has nodes id))

(defn- teardown-aux! [aux]
  (when (map? aux)
    (doseq [ch (:channels aux)] (stop-and-disconnect! ch))
    (when-let [sink (:sink-gain aux)] (stop-and-disconnect! sink))
    (when-let [src (:source aux)] (stop-and-disconnect! src))
    (when-let [stream (:stream aux)]
      (doseq [track (.getTracks stream)] (.stop track)))
    (when-let [el (:element aux)]
      (try
        (.pause el)
        (.removeAttribute el "src")
        (.load el)
        (catch js/Error _)))
    (doseq [[k v] aux]
      (when (and (not (#{:channels :sink-gain :out-gain :audio-in :data :source :stream :element} k))
                 (some? v))
        (stop-and-disconnect! v)))))

(defn reset-graph!
  "Stops and disconnects every live node and clears bookkeeping, leaving the
   context, the master bus and loaded samples in place for the next graph."
  [{:keys [nodes aux-nodes node-types node-data edges timelines] :as rt}]
  (.forEach nodes (fn [node _id]
                    (when-not (master-bus-node? rt node)
                      (stop-and-disconnect! node))))
  (.forEach aux-nodes (fn [aux _id] (teardown-aux! aux)))
  (.clear nodes)
  (.clear aux-nodes)
  (.clear node-types)
  (.clear node-data)
  (reset! edges #{})
  (.clear timelines))

(defn stop-all!
  "Stops and disconnects every live node, clears bookkeeping. Used for full
   teardown (test isolation / context close) — unlike reset-graph!, this also
   drops the master bus and loaded samples."
  [{:keys [nodes aux-nodes node-types node-data buffers edges timelines master-bus-state]}]
  (.forEach nodes (fn [node _id] (stop-and-disconnect! node)))
  (when-let [bus (some-> master-bus-state deref :node)]
    (stop-and-disconnect! bus))
  (when master-bus-state
    (reset! master-bus-state {:ctx nil :node nil :gain 1.0}))
  (.forEach aux-nodes (fn [aux _id] (teardown-aux! aux)))
  (.clear nodes)
  (.clear node-types)
  (.clear node-data)
  (when buffers (.clear buffers))
  (.clear aux-nodes)
  (reset! edges #{})
  (.clear timelines))

(defn mount!
  "Instantiates a flow {:nodes {id {:type :data}} :edges [..]} on this
   runtime and returns rt. Nodes of type \"module\" are grouping placeholders
   and are skipped. Assumes the worklets the flow needs are registered."
  [rt {:keys [nodes edges]}]
  (let [real (into {} (filter (fn [[_ node]] (not= (name (:type node)) "module"))) nodes)]
    (doseq [[id node] real]
      (create-node! rt {:id id :type (keyword (:type node)) :data (:data node)}))
    (doseq [e edges]
      (connect! rt {:source-id (:source e) :source-handle (:sourceHandle e)
                    :target-id (:target e) :target-handle (:targetHandle e)}))
    rt))

(defn unmount! [rt]
  (doseq [id (js/Array.from (.keys (:nodes rt)))] (destroy-node! rt id))
  rt)

;; ---- context lifecycle -----------------------------------------------

(defn resume!
  "Runs the context and opens the audio inputs that were created deferred."
  [{:keys [ctx] :as rt}]
  (attach-deferred-inputs! rt)
  (when (and ctx (#{"suspended" "interrupted"} (.-state ctx)))
    (some-> (.resume ctx) (.catch (fn [_])))))

(defn suspend! [{:keys [ctx]}]
  (when (and ctx (= (.-state ctx) "running"))
    (some-> (.suspend ctx) (.catch (fn [_])))))

(defn panic!
  "Stops and disconnects every node except the master bus, tears down the aux
   nodes (streams, media elements, constant sources) and suspends the context.
   Worklets are told to stop, so none stays queued on the audio thread."
  [{:keys [aux-nodes] :as rt}]
  (.forEach (:nodes rt) (fn [node _id]
                          (when-not (master-bus-node? rt node)
                            (stop-and-disconnect! node))))
  (.forEach aux-nodes (fn [aux _id] (teardown-aux! aux)))
  (.clear aux-nodes)
  (suspend! rt))

;; ---- tap access --------------------------------------------------------

(defn get-node [rt id] (.get (:nodes rt) id))

(defn set-aux-param!
  "Moves the aux source `aux-key` of node `id` to `value`, at `at` or now. `tc`
   approaches it with that time constant, which is how a glide is written;
   `:voct` otherwise jumps, as a pitch must."
  [{:keys [ctx aux-nodes]} {:keys [id aux-key value at tc]}]
  (when-let [aux (.get aux-nodes id)]
    (when-let [node (get aux aux-key)]
      (when-let [param (.-offset node)]
        (let [t (double (or at (when ctx (.-currentTime ctx)) 0.0))
              v (double value)
              live? (and ctx (= "running" (.-state ctx)) (nil? at))]
          (cond
            tc (.setTargetAtTime param v t tc)

            (and live? (not= :voct aux-key))
            (do (.cancelScheduledValues param t)
                (.setTargetAtTime param v t (case aux-key
                                              :gate       0.003
                                              :velocity   0.005
                                              :pitch-bend 0.008
                                              0.015)))

            :else (.setValueAtTime param v t)))))))

(def ^:private pulse-seconds
  "Long enough that a pulse scheduled at a slightly stale currentTime is still
   rendered."
  0.01)

(defn pulse-aux!
  "Sends a 0-1-0 pulse from the aux source `aux-key` of node `id`, at `at` or now."
  [{:keys [ctx aux-nodes]} {:keys [id aux-key at]}]
  (when-let [param (some-> (.get aux-nodes id) (get aux-key) (.-offset))]
    (let [t (double (or at (when ctx (.-currentTime ctx)) 0.0))]
      (.setValueAtTime param 1 t)
      (.setValueAtTime param 0 (+ t pulse-seconds)))))
