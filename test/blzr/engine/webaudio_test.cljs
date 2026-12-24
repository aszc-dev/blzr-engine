(ns blzr.engine.webaudio-test
  "Catalog-wide Karma property test + spec quirk tests against Chrome's real
   Web Audio implementation."
  (:require [blzr.engine.catalog :as catalog]
            [blzr.engine.webaudio :as wa]
            [cljs.test :refer [deftest is testing async]]
            [clojure.test.check.generators :as gen]))

(def ^:private offline-unconstructible
  #{"MediaStreamAudioSourceNode"
    "MediaElementAudioSourceNode"
    "MediaStreamAudioDestinationNode"})

(defn- close-f32? [want got]
  (<= (js/Math.abs (- want got)) (* 1e-5 (js/Math.max 1 (js/Math.abs want)))))

(defn- sample-values [ctx cat-node {:keys [name widget min max enum presets]}]
  (case widget
    :param
    (let [lo (or (wa/resolve-bound ctx cat-node {} min) -1.0)
          hi (or (wa/resolve-bound ctx cat-node {} max) 1.0)]
      (gen/sample (gen/double* {:min lo :max hi :NaN? false :infinite? false}) 5))

    :enum
    (remove #{"custom"} enum)

    :bool
    [true false]

    :number
    (cond
      (= name :fftSize)               [32 256 2048 32768]
      (= name :minDecibels)           [-120 -80 -40]
      (= name :maxDecibels)           [-50 -20 0]
      (= name :smoothingTimeConstant) [0.0 0.5 0.99]
      (and (number? min) (number? max))
      (gen/sample (gen/double* {:min min :max max :NaN? false :infinite? false}) 4)
      :else [0.0 0.5 2.0])

    :object
    (seq presets)

    nil))

(deftest every-catalog-node-mounts-and-accepts-generated-in-range-writes
  (let [ctx (js/OfflineAudioContext. 2 128 48000)]
    (doseq [[k cat-node] catalog/nodes
            :let [iface (:interface cat-node)]
            :when (and iface (not (contains? offline-unconstructible iface)))]
      (testing (str (name k) " (" iface ")")
        (let [node (wa/create! ctx cat-node {})]
          (is (some? node))
          (doseq [{:keys [name widget construct?] :as m} (:members cat-node)
                  :when (and (not construct?)
                             (contains? #{:param :enum :bool :number :object} widget))
                  :let [vals (sample-values ctx cat-node m)]
                  :when (seq vals)]
            (doseq [v vals]
              (when-not (= ::wa/rebuild (wa/write! ctx node cat-node name v))
                (let [got (wa/read-member node cat-node name)]
                  (case widget
                    :param  (is (close-f32? v got) (str k " " name " wrote " v " got " got))
                    :number (is (close-f32? v got) (str k " " name " wrote " v " got " got))
                    :bool   (is (= v got) (str k " " name))
                    :enum   (is (= v got) (str k " " name))
                    :object (is (some? got) (str k " " name))))))))))))

(deftest destination-is-singleton
  (let [ctx (js/OfflineAudioContext. 2 128 48000)
        n   (wa/create! ctx (catalog/node :out) {})]
    (is (identical? (.-destination ctx) n))))

(deftest oscillator-glottal-uses-periodic-wave-and-recovers
  (let [ctx  (js/OfflineAudioContext. 1 128 48000)
        spec (catalog/node :osc)
        node (wa/create! ctx spec {:type "glottal"})]
    (is (= "custom" (.-type node)))
    (wa/write! ctx node spec :type "sawtooth")
    (is (= "sawtooth" (.-type node)))
    (wa/write! ctx node spec :type "glottal")
    (is (= "custom" (.-type node)))))

(deftest oscillator-partials-build-a-custom-wave
  (let [ctx  (js/OfflineAudioContext. 1 128 48000)
        spec (catalog/node :osc)
        node (wa/create! ctx spec {:type "custom" :periodicWave [1 0.5 0 0.25]})]
    (is (= "custom" (.-type node)))
    (wa/write! ctx node spec :periodicWave nil)
    (is (= "sine" (.-type node)))
    (wa/write! ctx node spec :periodicWave [0 1])
    (wa/write! ctx node spec :type "custom")
    (is (= "custom" (.-type node)))))

(deftest convolver-normalize-applies-at-construction-and-on-write
  (let [ctx  (js/OfflineAudioContext. 2 128 48000)
        spec (catalog/node :reverb)
        n1   (wa/create! ctx spec {:normalize false :ir "room"})
        n2   (wa/create! ctx spec {:normalize true :ir "room"})]
    (is (false? (.-normalize n1)))
    (is (true? (.-normalize n2)))
    (is (instance? js/AudioBuffer (.-buffer n1)))
    (wa/write! ctx n2 spec :normalize false)
    (is (false? (.-normalize n2)))))

(deftest analyser-decibels-ordering-and-fft-size-snapping
  (let [ctx  (js/OfflineAudioContext. 1 128 48000)
        spec (catalog/node :scope)
        node (wa/create! ctx spec {})]
    (wa/write! ctx node spec :minDecibels -10)
    (is (< (.-minDecibels node) (.-maxDecibels node)))
    (wa/write! ctx node spec :maxDecibels -120)
    (is (< (.-minDecibels node) (.-maxDecibels node)))
    (wa/write! ctx node spec :fftSize 300)
    (is (= 256 (.-fftSize node)))
    (wa/write! ctx node spec :fftSize 999999)
    (is (= 32768 (.-fftSize node)))))

(deftest waveshaper-curve-enforces-min-length
  (let [ctx  (js/OfflineAudioContext. 1 128 48000)
        spec (catalog/node :dist)
        node (wa/create! ctx spec {:curve "fuzz"})]
    (is (instance? js/Float32Array (.-curve node)))
    (is (>= (.-length (.-curve node)) 2))
    (is (thrown-with-msg? js/Error #"curve length"
                          (wa/write! ctx node spec :curve [0.5])))))

(deftest iir-filter-constructs-and-validates-coefficients
  (let [ctx  (js/OfflineAudioContext. 1 128 48000)
        spec (catalog/node :iir)
        node (wa/create! ctx spec {:feedforward [0.5 0.5] :feedback [1.0 -0.2]})]
    (is (instance? js/IIRFilterNode node))
    (is (thrown-with-msg? js/Error #"feedback\[0\]"
                          (wa/create! ctx spec {:feedforward [1.0] :feedback [0.0 1.0]})))
    (is (thrown-with-msg? js/Error #"1\.\.20"
                          (wa/create! ctx spec {:feedforward (repeat 21 0.1) :feedback [1.0]})))))

(deftest media-and-stream-out-construct-on-live-audio-context
  (let [ctx (js/AudioContext.)]
    (try
      (let [media-node  (wa/create! ctx (catalog/node :media) {:mediaElement "data:audio/wav;base64,"})
            stream-node (wa/create! ctx (catalog/node :stream-out) {})]
        (is (instance? js/MediaElementAudioSourceNode media-node))
        (is (= "anonymous" (.. media-node -mediaElement -crossOrigin)))
        (is (= ::wa/rebuild (wa/write! ctx media-node (catalog/node :media) :mediaElement "data:audio/wav;base64,AA")))
        (is (= ::wa/rebuild (wa/write! ctx (.createGain ctx) (catalog/node :in) :mediaStream "default")))
        (is (instance? js/MediaStreamAudioDestinationNode stream-node))
        (is (instance? js/MediaStream (.-stream stream-node))))
      (finally
        (.close ctx)))))

(deftest symbolic-bounds-resolve-against-context-and-data
  (let [ctx (js/OfflineAudioContext. 1 128 48000)
        dly (catalog/node :dly)]
    (is (= 24000.0 (wa/resolve-bound ctx (catalog/node :flt) {} :nyquist)))
    (is (= -24000.0 (wa/resolve-bound ctx (catalog/node :osc) {} :-nyquist)))
    (is (= 5.0 (wa/resolve-bound ctx dly {} :max-delay-time)))
    (is (= 2.5 (wa/resolve-bound ctx dly {:maxDelayTime 2.5} :max-delay-time)))))

(deftest constructor-only-options-apply-at-create-and-request-rebuild-on-write
  (let [ctx   (js/OfflineAudioContext. 2 128 48000)
        split (catalog/node :split)
        merge (catalog/node :merge)
        dly   (catalog/node :dly)
        sn    (wa/create! ctx split {:numberOfOutputs 4})
        mn    (wa/create! ctx merge {:numberOfInputs 4})
        dn    (wa/create! ctx dly {:maxDelayTime 3.0})]
    (is (= 4 (.-numberOfOutputs sn)))
    (is (= 4 (.-numberOfInputs mn)))
    (is (= ::wa/rebuild (wa/write! ctx sn split :numberOfOutputs 8)))
    (is (= ::wa/rebuild (wa/write! ctx mn merge :numberOfInputs 8)))
    (is (= ::wa/rebuild (wa/write! ctx dn dly :maxDelayTime 6.0)))))

(deftest scheduled-sources-start-and-render-audio
  (async done
    (let [ctx (js/OfflineAudioContext. 1 256 48000)
          cs  (wa/create! ctx (catalog/node :const) {:offset 0.75})]
      (.connect cs (.-destination ctx))
      (.then (.startRendering ctx)
             (fn [buf]
               (is (close-f32? 0.75 (aget (.getChannelData buf 0) 64)))
               (done))))))

(def ^:private voice-processing-off
  {:echoCancellation false :noiseSuppression false :autoGainControl false})

(deftest audio-constraints-switch-voice-processing-off
  (doseq [[v expected] [[nil voice-processing-off]
                        ["" voice-processing-off]
                        ["default" voice-processing-off]
                        ["mic-1" (assoc voice-processing-off :deviceId {:exact "mic-1"})]]]
    (is (= expected (js->clj (wa/audio-constraints v) :keywordize-keys true))
        (pr-str v))))

(defn- channel [buffer ch] (vec (.getChannelData buffer ch)))

(deftest impulse-responses-repeat-bit-for-bit
  (let [ctx (js/OfflineAudioContext. 2 128 48000)]
    (doseq [ir-type ["hall" "room" "plate" "spring" "other"]
            :let [a (wa/generate-impulse-response ctx ir-type)
                  b (wa/generate-impulse-response ctx ir-type)]]
      (is (= (channel a 0) (channel b 0)) ir-type)
      (is (= (channel a 1) (channel b 1)) ir-type)
      (is (not= (channel a 0) (channel a 1)) "channels differ"))
    (is (not= (channel (wa/generate-impulse-response ctx "room" 1) 0)
              (channel (wa/generate-impulse-response ctx "room" 2) 0)))))

(deftest soft-limit-passes-quiet-signals-and-rounds-off-loud-ones
  (let [curve (wa/make-distortion-curve "soft-limit")
        n     (.-length curve)
        at    (fn [x]
                (let [v (* (/ (dec n) 2) (inc x))
                      i (min (- n 2) (js/Math.floor v))]
                  (+ (aget curve i) (* (- v i) (- (aget curve (inc i)) (aget curve i))))))]
    (is (< (js/Math.abs (at 0)) 1e-7))
    (doseq [x [0.1 0.5 0.7]]
      (is (< (js/Math.abs (- x (at x))) 1e-6))
      (is (< (js/Math.abs (+ x (at (- x)))) 1e-6)))
    (doseq [x [0.8 1]]
      (is (< (js/Math.abs (- (at x) (+ 0.7 (* 0.25 (js/Math.tanh (/ (- x 0.7) 0.25)))))) 1e-6)))
    (is (every? #(<= -1 % 1) (array-seq curve)))))
