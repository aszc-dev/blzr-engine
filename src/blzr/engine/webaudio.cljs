(ns blzr.engine.webaudio
  "Generic Web Audio node construction, writing, type-keyed value resolvers and
   spec quirks driven by `blzr.engine.catalog`."
  (:require [blzr.engine.dsp.metal :as metal]
            [blzr.engine.dsp.periodic-wave :as periodic-wave]
            [clojure.string :as str]
            [goog.object :as gobj]))

(def ^:private scheduled-interfaces
  #{"OscillatorNode" "ConstantSourceNode"})

(def ^:dynamic *start-at*
  "Context time at which sources created now start, or nil to start them at
   once. A runtime batch binds it so a whole graph starts in phase."
  nil)

(defn start!
  "Starts a scheduled source at `*start-at*`, or at once when it is unbound."
  [node]
  (if-some [t *start-at*]
    (.start node t)
    (.start node)))

(defn- soft-limit [x]
  (let [magnitude (js/Math.abs x)]
    (if (<= magnitude 0.7)
      x
      (* (js/Math.sign x) (+ 0.7 (* 0.25 (js/Math.tanh (/ (- magnitude 0.7) 0.25))))))))

(defn make-distortion-curve [curve-type]
  (let [n 44100
        curve (js/Float32Array. n)]
    (dotimes [i n]
      (let [x (dec (* 2 (/ i n)))]
        (aset curve i
              (case curve-type
                "clean" x
                "soft"  (js/Math.tanh (* 2 x))
                "hard"  (js/Math.max -1 (js/Math.min 1 (* 3 x)))
                "fuzz"  (let [sign (if (>= x 0) 1 -1)]
                          (* sign (- 1 (js/Math.exp (* -10 (js/Math.abs x))))))
                "soft-limit" (soft-limit (dec (* 2 (/ i (dec n)))))
                x))))
    curve))

(defn mulberry32 [seed]
  (let [state (volatile! (bit-or seed 0))]
    (fn []
      (let [s (vswap! state #(bit-or (+ % 0x6D2B79F5) 0))
            t (js/Math.imul (bit-xor s (unsigned-bit-shift-right s 15)) (bit-or s 1))
            t (bit-xor t (+ t (js/Math.imul (bit-xor t (unsigned-bit-shift-right t 7)) (bit-or t 61))))]
        (/ (unsigned-bit-shift-right (bit-xor t (unsigned-bit-shift-right t 14)) 0)
           4294967296)))))

(defn- impulse-response-shape [ir-type]
  (case ir-type
    "hall"   {:duration 3.0 :decay-rate 2.0 :seed 1}
    "room"   {:duration 1.0 :decay-rate 1.5 :seed 2}
    "plate"  {:duration 2.0 :decay-rate 3.0 :seed 3}
    "spring" {:duration 0.5 :decay-rate 5.0 :seed 4}
    {:duration 1.0 :decay-rate 2.0 :seed 5}))

(defn impulse-response-channels
  ([ir-type sample-rate]
   (impulse-response-channels ir-type sample-rate (:seed (impulse-response-shape ir-type))))
  ([ir-type sample-rate seed]
   (let [{:keys [duration decay-rate]} (impulse-response-shape ir-type)
         length (int (* duration sample-rate))
         random (mulberry32 seed)
         decaying-noise (fn []
                          (let [data (js/Float32Array. length)]
                            (dotimes [i length]
                              (let [t (/ i sample-rate)]
                                (aset data i (* (dec (* 2 (random)))
                                                (js/Math.exp (- (* decay-rate (/ t duration))))))))
                            data))]
     [(decaying-noise) (decaying-noise)])))

(defn generate-impulse-response
  ([ctx ir-type]
   (generate-impulse-response ctx ir-type (:seed (impulse-response-shape ir-type))))
  ([ctx ir-type seed]
   (let [sample-rate (.-sampleRate ctx)
         channels (impulse-response-channels ir-type sample-rate seed)
         buffer (.createBuffer ctx 2 (.-length (first channels)) sample-rate)]
     (doseq [[ch data] (map-indexed vector channels)]
       (.copyToChannel buffer data ch))
     buffer)))

(defn make-glottal-wave
  "Create a PeriodicWave with 1/n^2 harmonic amplitudes (-12 dB/oct glottal rolloff)."
  [ctx]
  (let [n 64
        real (js/Float32Array. (inc n))
        imag (js/Float32Array. (inc n))]
    (dotimes [i n]
      (let [k (inc i)]
        (aset imag k (/ 1.0 (* k k)))))
    (.createPeriodicWave ctx real imag)))

(defn- strip-nullable [idl-type]
  (when idl-type
    (str/replace idl-type #"\s*\?$" "")))

(defn- resolve-float32-array [v _ctx]
  (let [arr (cond
              (instance? js/Float32Array v) v
              (string? v)                   (make-distortion-curve v)
              (sequential? v)               (js/Float32Array. (clj->js v))
              :else                         v)]
    (when (and (instance? js/Float32Array arr) (< (.-length arr) 2))
      (throw (ex-info "WaveShaper curve length must be >= 2" {:length (.-length arr)})))
    arr))

(def ^:private metal-buffer
  "AudioBuffers do not belong to a context, so one copy serves every Sampler."
  (memoize
   (fn [shape-name]
     (let [{:keys [samples sample-rate]} (metal/waveform shape-name)
           buffer (js/AudioBuffer. #js {:length (alength samples) :sampleRate sample-rate})]
       (.copyToChannel buffer (js/Float32Array. samples) 0)
       buffer))))

(defn- resolve-audio-buffer [v ctx]
  (cond
    (instance? js/AudioBuffer v)  v
    (some #{v} metal/names)       (metal-buffer v)
    (string? v)                   (generate-impulse-response ctx v)
    :else                         v))

(defn make-partials-wave
  "Create a PeriodicWave from sine partial amplitudes: element k is the
   amplitude of harmonic k+1, RMS-normalized so loudness stays steady across
   spectra."
  [ctx partials]
  (let [scaled (periodic-wave/rms-normalize partials)
        size   (max 2 (inc (count scaled)))
        real   (js/Float32Array. size)
        imag   (js/Float32Array. size)]
    (doseq [[i a] (map-indexed vector scaled)]
      (aset imag (inc i) a))
    (.createPeriodicWave ctx real imag #js {:disableNormalization true})))

(defn- resolve-periodic-wave [v ctx]
  (cond
    (instance? js/PeriodicWave v) v
    (= v "glottal")               (make-glottal-wave ctx)
    (sequential? v)               (make-partials-wave ctx v)
    :else                         v))

(defn- resolve-double-seq [v _ctx]
  (if (sequential? v)
    (clj->js (mapv double v))
    v))

(defn- resolve-media-element [v _ctx]
  (cond
    (and (exists? js/HTMLMediaElement) (instance? js/HTMLMediaElement v)) v
    (and (string? v) (seq v)) (let [el (js/Audio.)]
                                (set! (.-crossOrigin el) "anonymous")
                                (set! (.-src el) v)
                                el)
    :else v))

(defn audio-constraints [v]
  (let [constraints #js {:echoCancellation false
                         :noiseSuppression false
                         :autoGainControl false}]
    (when (and (string? v) (seq v) (not= v "default"))
      (set! (.-deviceId constraints) #js {:exact v}))
    constraints))

(defn resolve-media-stream
  "Resolves a `:mediaStream` value (nil, \"default\", a deviceId string, or an
   existing MediaStream) to a Promise of a MediaStream."
  [v]
  (cond
    (and (exists? js/MediaStream) (instance? js/MediaStream v))
    (js/Promise.resolve v)

    (and (exists? js/navigator) (.-mediaDevices js/navigator))
    (.getUserMedia (.-mediaDevices js/navigator)
                   #js {:audio (audio-constraints v)})

    :else
    (js/Promise.reject (js/Error. "MediaDevices API not available"))))

(defn list-audio-inputs
  "Returns a Promise of `[{:id deviceId :label label}]` for available audio input devices."
  []
  (if (and (exists? js/navigator)
           (.-mediaDevices js/navigator)
           (.-enumerateDevices (.-mediaDevices js/navigator)))
    (-> (.enumerateDevices (.-mediaDevices js/navigator))
        (.then (fn [devices]
                 (->> (array-seq devices)
                      (filter #(= "audioinput" (.-kind %)))
                      (map-indexed (fn [i d]
                                     {:id    (.-deviceId d)
                                      :label (let [l (.-label d)]
                                               (if (seq l) l (str "Audio Input " (inc i))))}))
                      vec))))
    (js/Promise.resolve [])))

(def default-resolvers
  {"Float32Array"     resolve-float32-array
   "AudioBuffer"      resolve-audio-buffer
   "PeriodicWave"     resolve-periodic-wave
   "sequence<double>" resolve-double-seq
   "HTMLMediaElement" resolve-media-element})

(defn resolve-value
  "Resolves a high-level value `v` to a Web Audio object using `resolvers` keyed
   by IDL type."
  ([idl-type v ctx] (resolve-value idl-type v ctx default-resolvers))
  ([idl-type v ctx resolvers]
   (if-let [f (get resolvers (strip-nullable idl-type))]
     (f v ctx)
     v)))

(defn- member-default [catalog-node member-kw]
  (some #(when (= member-kw (:name %)) (:default %)) (:members catalog-node)))

(defn resolve-bound
  "Resolves a symbolic member bound (`:nyquist`, `:-nyquist`, `:max-delay-time`)
   to a concrete number for `ctx` and `data`."
  [ctx catalog-node data bound]
  (case bound
    :nyquist        (/ (.-sampleRate ctx) 2.0)
    :-nyquist       (- (/ (.-sampleRate ctx) 2.0))
    :max-delay-time (double (or (:maxDelayTime data) (member-default catalog-node :maxDelayTime) 1.0))
    (when (number? bound) (double bound))))

(defn find-member
  "Finds a member in `catalog-node` by its IDL `:name` or patch alias `:as`.
   Prefers writable/constructor members over readonly readouts when an interface
   exposes both under the same name."
  [catalog-node member-kw]
  (let [matches (filter #(or (= member-kw (:name %)) (= member-kw (:as %)))
                        (:members catalog-node))]
    (or (some #(when (not= :readout (:widget %)) %) matches)
        (first matches))))

(defn- snap-fft-size [v]
  (let [clamped (js/Math.max 32 (js/Math.min 32768 (js/Math.round (double v))))
        p (js/Math.round (/ (js/Math.log clamped) js/Math.LN2))]
    (int (js/Math.pow 2 (js/Math.max 5 (js/Math.min 15 p))))))

(defn- validate-iir-opts! [opts]
  (let [ff (get opts "feedforward")
        fb (get opts "feedback")]
    (when (or (nil? ff) (nil? fb))
      (throw (ex-info "IIRFilterNode requires feedforward and feedback coefficients" {:opts opts})))
    (let [ff-n (.-length ff)
          fb-n (.-length fb)]
      (when (or (< ff-n 1) (> ff-n 20) (< fb-n 1) (> fb-n 20))
        (throw (ex-info "IIRFilterNode coefficients length must be 1..20"
                        {:feedforward ff-n :feedback fb-n})))
      (when (zero? (aget fb 0))
        (throw (ex-info "IIRFilterNode feedback[0] must be non-zero" {:feedback fb}))))))

(defn- member-input-value [data {:keys [name as default]}]
  (cond
    (and as (contains? data as))     (get data as)
    (contains? data name)            (get data name)
    (some? default)                  default
    :else                            nil))

(defn- build-options [ctx {:keys [interface members]} data resolvers]
  (let [base
        (reduce
         (fn [acc {:keys [name widget type] :as m}]
           (if (contains? #{:readout :event :method} widget)
             acc
             (let [v (member-input-value data m)]
               (cond
                 (nil? v) acc

                 (and (= interface "OscillatorNode") (= name :type) (= v "glottal"))
                 (assoc acc "periodicWave" (resolve-value "PeriodicWave" "glottal" ctx resolvers))

                 (and (= interface "OscillatorNode") (= name :type) (= v "custom"))
                 acc

                 (and (= interface "ConvolverNode") (= name :normalize))
                 (assoc acc "disableNormalization" (not (boolean v)))

                 (and (= interface "ConvolverNode") (= name :disableNormalization))
                 (if (contains? acc "disableNormalization") acc (assoc acc "disableNormalization" (boolean v)))

                 (and (= interface "AnalyserNode") (= name :fftSize))
                 (assoc acc "fftSize" (snap-fft-size v))

                 (= :object widget)
                 (assoc acc (clojure.core/name name) (resolve-value type v ctx resolvers))

                 :else
                 (assoc acc (clojure.core/name name) v)))))
         {}
         members)]
    (when (= interface "IIRFilterNode")
      (validate-iir-opts! base))
    base))

(defn create!
  "Constructs a live Web Audio node from its `catalog-node` definition and
   initial `data` using `new XNode(ctx, options)` plus spec quirks."
  ([ctx catalog-node data] (create! ctx catalog-node data default-resolvers))
  ([ctx {:keys [interface] :as catalog-node} data resolvers]
   (if (= interface "AudioDestinationNode")
     (.-destination ctx)
     (let [ctor (gobj/get js/globalThis interface)]
       (when-not ctor
         (throw (ex-info (str "Web Audio constructor not available: " interface)
                         {:interface interface})))
       (let [opts (build-options ctx catalog-node (or data {}) resolvers)
             js-opts (js-obj)
             _ (doseq [[k v] opts] (gobj/set js-opts k v))
             node (js/Reflect.construct ctor #js [ctx js-opts])]
         (when (or (contains? scheduled-interfaces interface)
                   (and (= interface "AudioBufferSourceNode") (some? (.-buffer node))))
           (start! node))
         node)))))

(defn- write-param! [ctx param value smooth-tc]
  (if (and smooth-tc (pos? smooth-tc))
    (let [now (.-currentTime ctx)]
      (.cancelScheduledValues param now)
      (.setTargetAtTime param value now smooth-tc))
    (set! (.-value param) value)))

(defn write!
  "Writes `value` to `member-kw` on a live Web Audio `node` according to its
   `catalog-node` spec. Returns `::rebuild` when a constructor-only option
   changes; otherwise updates the node in place."
  ([ctx node catalog-node member-kw value]
   (write! ctx node catalog-node member-kw value {}))
  ([ctx node {:keys [interface] :as catalog-node} member-kw value {:keys [smooth-tc resolvers]
                                                                   :or {resolvers default-resolvers}}]
   (if-let [{:keys [name widget type construct?]} (find-member catalog-node member-kw)]
     (let [prop-name (clojure.core/name name)]
       (cond
         (and (= interface "OscillatorNode") (= name :type) (= value "glottal"))
         (.setPeriodicWave node (resolve-value "PeriodicWave" "glottal" ctx resolvers))

         (and (= interface "OscillatorNode") (= name :type) (= value "custom"))
         nil

         (and (= interface "OscillatorNode") (= name :periodicWave))
         (if (some? value)
           (.setPeriodicWave node (resolve-value "PeriodicWave" value ctx resolvers))
           (set! (.-type node) "sine"))

         (and (= interface "AudioBufferSourceNode") (= name :buffer))
         ::rebuild

         construct?
         ::rebuild

         (and (= interface "ConvolverNode") (= name :normalize))
         (do (set! (.-normalize node) (boolean value))
             (when-let [buf (.-buffer node)]
               (set! (.-buffer node) buf)))

         (and (= interface "AnalyserNode") (= name :fftSize))
         (set! (.-fftSize node) (snap-fft-size value))

         (and (= interface "AnalyserNode") (= name :minDecibels))
         (do (when (>= value (.-maxDecibels node))
               (set! (.-maxDecibels node) (+ value 1.0)))
             (set! (.-minDecibels node) value))

         (and (= interface "AnalyserNode") (= name :maxDecibels))
         (do (when (<= value (.-minDecibels node))
               (set! (.-minDecibels node) (- value 1.0)))
             (set! (.-maxDecibels node) value))

         (= :param widget)
         (when-let [p (gobj/get node prop-name)]
           (write-param! ctx p value smooth-tc))

         (= :object widget)
         (gobj/set node prop-name (resolve-value type value ctx resolvers))

         :else
         (gobj/set node prop-name value)))
     (let [prop-name (clojure.core/name member-kw)
           prop (gobj/get node prop-name)]
       (if (instance? js/AudioParam prop)
         (write-param! ctx prop value smooth-tc)
         (gobj/set node prop-name value))))))

(defn read-member
  "Reads the current value of `member-kw` from a live Web Audio `node`."
  [node catalog-node member-kw]
  (if-let [{:keys [name widget]} (find-member catalog-node member-kw)]
    (let [prop (gobj/get node (clojure.core/name name))]
      (if (= :param widget)
        (.-value prop)
        prop))
    (let [prop (gobj/get node (clojure.core/name member-kw))]
      (if (instance? js/AudioParam prop)
        (.-value prop)
        prop))))
