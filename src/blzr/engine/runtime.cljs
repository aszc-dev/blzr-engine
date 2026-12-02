(ns blzr.engine.runtime
  "Headless Web Audio core. No re-frame require — every op takes an explicit
   Runtime handle so tests and offline rendering can mount a graph on a
   private OfflineAudioContext without touching a live context."
  (:require
   [blzr.engine.automation :as automation]
   [blzr.engine.catalog :as catalog]
   [blzr.engine.webaudio :as webaudio]
   [lambdaisland.glogi :as log]
   [goog.object :as gobj]))

(defrecord Runtime [ctx nodes aux-nodes node-types node-data edges timelines node-specs worklet-base worklets-ready?])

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
                  :edges (atom #{})
                  :timelines (js/Map.)
                  :node-specs node-specs
                  :worklet-base worklet-base
                  :worklets-ready? false})))

(defn create-audio-context []
  (js/AudioContext.))

;; ---- worklets -----------------------------------------------------------

(def worklet-files
  ["mul-processor.js"
   "add-processor.js"
   "noise-processor.js"
   "env-follow-processor.js"
   "granular-processor.js"])

(defn add-worklet-module!
  "Loads one AudioWorklet module into the runtime's context; returns a Promise
   of the runtime. Works on a running context. A processor name can be
   registered only once per context, so a reloaded module needs a new one."
  [{:keys [ctx] :as rt} url]
  (.then (.addModule (.-audioWorklet ctx) url) (constantly rt)))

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
          (when (exists? (.-start node)) (.start node))
          node))
      (do (log/error :audio {:msg "Unknown WebAudio factory" :method factory-method-name})
          nil))))

;; ---- node lifecycle -------------------------------------------------------

(defn create-node!
  "Creates the Web Audio node for {:keys [id type data]} from its spec."
  [{:keys [ctx nodes aux-nodes node-types node-data node-specs]} {:keys [id type data]}]
  (let [spec (get node-specs type)]
    (.set node-types id type)
    (.set node-data id (or data {}))

    (cond
      (= type :out)
      (do
        (.set nodes id (.-destination ctx))
        (log/info :audio {:msg "Registered Output Node" :id id}))

      (= :midi-cv (:category spec))
      (let [make-cs (fn []
                      (let [cs (.createConstantSource ctx)]
                        (set! (.. cs -offset -value) 0)
                        (.start cs)
                        cs))
            [_main-out & aux-outs] (:cv-outputs spec)]
        (.set nodes id (make-cs))
        (when (seq aux-outs)
          (.set aux-nodes id (into {} (map (fn [k] [k (make-cs)]) aux-outs))))
        (log/info :audio {:msg "Created MIDI CV Node" :id id :type type}))

      (= type :sampler)
      (let [gain (.createGain ctx)]
        (set! (.. gain -gain -value) 1.0)
        (.set nodes id gain)
        (log/info :audio {:msg "Created Sampler (GainNode wrapper)" :id id}))

      (= type :mic)
      (let [gain (.createGain ctx)]
        (set! (.. gain -gain -value) 1.0)
        (.set nodes id gain)
        (-> (.. js/navigator -mediaDevices (getUserMedia #js {:audio true}))
            (.then (fn [stream]
                     (let [source (.createMediaStreamSource ctx stream)]
                       (.connect source gain)
                       (.set aux-nodes id {:stream stream :source source})
                       (log/info :audio {:msg "Microphone active" :id id}))))
            (.catch (fn [err]
                      (log/error :audio {:msg "Microphone access denied" :err err}))))
        (log/info :audio {:msg "Created Mic Node (waiting for permission)" :id id}))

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
              (when p (set! (.-value p) val))))
          (.set nodes id n)
          (log/info :audio {:msg "Created Operator Node" :type type}))
        (catch js/Error e
          (log/error :audio {:msg "Worklet create failed" :err e})))

      (and spec (:interface (catalog/node type)))
      (let [node (webaudio/create! ctx (catalog/node type) data)]
        (.set nodes id node)
        (log/info :audio {:msg "Created Generic Node" :type type}))

      spec
      (when-let [node (create-legacy-native-node! ctx spec data)]
        (.set nodes id node)
        (log/info :audio {:msg "Created Generic Node" :type type}))

      :else
      (log/error :audio {:msg "No spec found for node type" :type type}))))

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
          res  (automation/write tl t abs {:cancel-and-hold? (fn? (.-cancelAndHoldAtTime p))})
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

(declare rebuild-node!)

(defn set-param!
  [{:keys [ctx nodes aux-nodes node-types node-data node-specs] :as rt} {:keys [id param value at]}]
  (let [node (.get nodes id)
        node-type (.get node-types id)
        processor-option? (set (:processor-options (get node-specs node-type)))
        cat-node (catalog/node node-type)]
    (when node
      (let [old-data (or (.get node-data id) {})
            new-data (assoc old-data param value)
            param-name (name param)]
        (.set node-data id new-data)
        (cond
          (processor-option? param)
          (.postMessage (.-port node) (clj->js {param value}))

          (and (= node-type :sampler) (case param (:detune :loop :playbackRate) param nil))
          (when-let [aux (.get aux-nodes id)]
            (when-let [source (:source aux)]
              (case param
                :playbackRate (set! (.. source -playbackRate -value) value)
                :detune       (set! (.. source -detune -value) value)
                :loop         (set! (.-loop source) value)
                nil)))

          (get-audio-param node param-name)
          (write-automation! rt {:id id
                                 :param param
                                 :at at
                                 :program [[:setTargetAtTime value 0 (smoothing-tc node-type param-name)]]})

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
  [{:keys [ctx nodes aux-nodes]} {:keys [id file]}]
  (let [gain-node (.get nodes id)
        reader (js/FileReader.)]
    (set! (.-onload reader)
          (fn [e]
            (-> (.decodeAudioData ctx (.. e -target -result))
                (.then (fn [buffer]
                         (when-let [old-aux (.get aux-nodes id)]
                           (when-let [old-src (:source old-aux)]
                             (try (.stop old-src) (catch js/Error _))
                             (.disconnect old-src)))

                         (let [source (.createBufferSource ctx)]
                           (set! (.-buffer source) buffer)
                           (.connect source gain-node)
                           (.start source)
                           (.set aux-nodes id {:buffer buffer :source source})
                           (log/info :audio {:msg "Sample loaded and playing" :id id}))))
                (.catch (fn [err]
                          (log/error :audio {:msg "Sample decode failed" :err err}))))))
    (.readAsArrayBuffer reader file)))

(defn play-sample!
  [{:keys [ctx nodes aux-nodes]} {:keys [id]}]
  (let [gain-node (.get nodes id)]
    (when-let [aux (.get aux-nodes id)]
      (when-let [buffer (:buffer aux)]
        (when-let [old-src (:source aux)]
          (try (.stop old-src) (catch js/Error _))
          (.disconnect old-src))

        (let [source (.createBufferSource ctx)]
          (set! (.-buffer source) buffer)
          (.connect source gain-node)
          (.start source)
          (.set aux-nodes id (assoc aux :source source))
          (log/info :audio {:msg "Sample retriggered" :id id}))))))

(defn- stop-and-disconnect! [node]
  (when node
    (try
      (when (exists? (.-stop node)) (.stop node))
      (when (exists? (.-disconnect node)) (.disconnect node))
      (catch js/Error _))))

(defn destroy-node!
  [{:keys [nodes aux-nodes node-types node-data edges timelines node-specs]} id]
  (when-let [node (.get nodes id)]
    (stop-and-disconnect! node)
    (.delete nodes id))

  (when-let [aux (.get aux-nodes id)]
    (let [spec (get node-specs (.get node-types id))]
      (if (= :midi-cv (:category spec))
        (doseq [[_ cs] aux] (stop-and-disconnect! cs))
        (do (stop-and-disconnect! (:source aux))
            (when-let [stream (:stream aux)]
              (doseq [track (.getTracks stream)]
                (.stop track))))))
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
                   (cv-set explicit))
              explicit

              :else
              (or (get (:handle-inference spec) target-handle)
                  (first (:cv-outputs spec)))))
          (keyword normalized-source-handle))
        aux-node (when (and effective-handle aux)
                   (get aux effective-handle))]
    (or aux-node (.get nodes source-id))))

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

(defn connect!
  [{:keys [nodes node-types edges node-specs] :as rt} {:keys [source-id target-id source-handle target-handle] :as edge}]
  (let [src (resolve-source-node rt source-id source-handle target-handle)
        tgt (.get nodes target-id)]

    (if (and src tgt)
      (try
        (let [handle-name (name (or target-handle "audio-in"))
              prop (gobj/get tgt handle-name)
              worklet-param (when (exists? (.-parameters tgt))
                              (.get (.-parameters tgt) handle-name))
              target-param (or prop worklet-param)

              src-type (.get node-types source-id)
              tgt-type (.get node-types target-id)
              src-spec (get node-specs src-type)
              tgt-spec (get node-specs tgt-type)
              output-idx (when src-spec
                           (handle->index (:output-indices src-spec) source-handle))
              input-idx (when tgt-spec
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
          (swap! edges conj (edge-record edge)))

        (catch js/Error e
          (log/error :audio {:msg "Connection Failed" :error e})))

      (log/warn :audio {:msg "Missing nodes for connection"}))))

(defn disconnect!
  [{:keys [nodes node-types edges node-specs] :as rt} {:keys [source-id target-id source-handle target-handle] :as edge}]
  (let [src (resolve-source-node rt source-id source-handle target-handle)
        tgt (.get nodes target-id)]
    (swap! edges disj (edge-record edge))
    (when (and src tgt)
      (try
        (let [tgt-type (.get node-types target-id)
              src-spec (get node-specs (.get node-types source-id))
              tgt-spec (get node-specs tgt-type)
              output-idx (when src-spec
                           (handle->index (:output-indices src-spec) source-handle))
              input-idx (when tgt-spec
                          (handle->index (:input-indices tgt-spec) target-handle))]

          (cond
            (and target-handle (not= target-handle "audio-in") (nil? input-idx))
            (if-let [param (get-audio-param tgt target-handle)]
              (.disconnect src param)
              (log/warn :audio {:msg "Parameter to disconnect doesn't exist" :param target-handle}))

            (or output-idx input-idx)
            (.disconnect src tgt (or output-idx 0) (or input-idx 0))

            :else
            (.disconnect src tgt)))

        (log/info :audio {:msg "Disconnected" :src source-id :tgt target-id})
        (catch js/Error e
          (log/warn :audio {:msg "Disconnect warning" :exception e}))))))

(defn rebuild-node!
  "Rebuilds node `id` in place with `new-data`, reconnecting every incident edge.
   Falls back to `fallback-data` if constructing the replacement throws."
  ([rt id new-data] (rebuild-node! rt id new-data nil))
  ([{:keys [node-types edges] :as rt} id new-data fallback-data]
   (when-let [node-type (.get node-types id)]
     (let [incident (filterv #(or (= id (:source-id %)) (= id (:target-id %))) @edges)]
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

;; ---- whole-graph ops -------------------------------------------------

(defn has-node? [{:keys [nodes]} id] (.has nodes id))

(defn reset-graph!
  "Disconnects every live node and clears bookkeeping, leaving the context
   running. Used by the OSC patch-apply protocol between full teardown and
   :audio/restore-graph rebuild."
  [{:keys [nodes aux-nodes node-types node-data edges timelines]}]
  (.forEach nodes (fn [node _id]
                    (try
                      (when (exists? (.-disconnect node)) (.disconnect node))
                      (catch js/Error _))))
  (.clear nodes)
  (.clear aux-nodes)
  (.clear node-types)
  (.clear node-data)
  (reset! edges #{})
  (.clear timelines))

(defn stop-all!
  "Stops and disconnects every live node, clears bookkeeping. Used for full
   teardown (test isolation / context close) — unlike reset-graph!, this also
   stops sources so nothing keeps playing after the context closes."
  [{:keys [nodes aux-nodes node-types node-data edges timelines]}]
  (.forEach nodes (fn [node _id]
                    (try
                      (when (exists? (.-stop node)) (.stop node))
                      (when (exists? (.-disconnect node)) (.disconnect node))
                      (catch js/Error _))))
  (.clear nodes)
  (.clear node-types)
  (.clear node-data)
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

(defn resume! [{:keys [ctx]}] (when (= (.-state ctx) "suspended") (.resume ctx)))
(defn suspend! [{:keys [ctx]}] (when (= (.-state ctx) "running") (.suspend ctx)))

(defn panic!
  [{:keys [ctx] :as rt}]
  (.forEach (:nodes rt) (fn [node _id]
                          (try
                            (when (exists? (.-disconnect node)) (.disconnect node))
                            (catch js/Error _))))
  (when (= (.-state ctx) "running") (.suspend ctx)))

;; ---- tap access --------------------------------------------------------

(defn get-node [rt id] (.get (:nodes rt) id))
