(ns blzr.engine.runtime-test
  "Mounts flows on private OfflineAudioContexts and checks what they render."
  (:require [cljs.test :refer [deftest is async testing]]
            [blzr.engine.catalog :as catalog]
            [blzr.engine.runtime :as rt]))

(def sine->out
  {:nodes {"o" {:type "osc" :data {:frequency 220 :type "sine"}}
           "out" {:type "out" :data {}}}
   :edges [{:source "o" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})

(deftest headless-offline-render-produces-sound
  (async done
    (let [offline (js/OfflineAudioContext. 2 22050 44100)
          r (rt/create-runtime offline)]
      (rt/mount! r sine->out)
      (.then (.startRendering offline) (fn [buf] (let [ch (.getChannelData buf 0) peak (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i))))] (is (> peak 0.01) "should render a non-silent sine") (is (js/isFinite peak) "no NaN/Inf") (done)))))))

(deftest a-batch-starts-every-source-at-its-start-time
  (async done
    (let [rate    44100
          offline (js/OfflineAudioContext. 1 (* rate 0.2) rate)
          r       (rt/create-runtime offline)
          t0      (rt/begin-batch! r 0.1)]
      (rt/mount! r sine->out)
      (rt/end-batch! r)
      (is (= 0.1 t0))
      (is (nil? (rt/batch-start r)) "closing the batch clears its start time")
      (.then (.startRendering offline)
             (fn [buf]
               (let [ch   (.getChannelData buf 0)
                     at   (long (* rate t0))
                     peak (fn [from to] (reduce (fn [m i] (max m (js/Math.abs (aget ch i)))) 0 (range from to)))]
                 (is (zero? (peak 0 at)) "silent before the batch start")
                 (is (> (peak at (.-length ch)) 0.01) "sounding after it")
                 (done)))))))

(deftest two-runtimes-are-isolated
  (let [a (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))
        b (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))]
    (is (not (identical? (:nodes a) (:nodes b))))
    (is (not (identical? (:ctx a) (:ctx b))))))

(deftest worklets-load-from-the-configured-base
  (async done
    (let [offline (js/OfflineAudioContext. 1 128 44100)
          r (rt/create-runtime offline {:worklet-base "/missing-worklets/"})]
      (.then (rt/register-worklets! r)
             (fn [_] (is false "registration should fail for a base with no worklets") (done))
             (fn [_] (is true) (done))))))

(deftest a-runtime-mounts-node-types-from-its-own-specs
  (let [r (rt/create-runtime (js/OfflineAudioContext. 1 128 44100)
                             {:node-specs (assoc catalog/node-specs
                                                 :half {:native-type "Gain"
                                                        :inputs [:audio-in]
                                                        :outputs [:audio-out]
                                                        :params {:gain {:type :audio-param :default 0.5}}})})]
    (rt/mount! r {:nodes {"h" {:type "half" :data {}}
                          "out" {:type "out" :data {}}}
                  :edges [{:source "h" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
    (is (= 0.5 (.. (rt/get-node r "h") -gain -value)))))

(def dc-processor-source
  "registerProcessor('dc-test-processor', class extends AudioWorkletProcessor {
     process(_inputs, outputs) { outputs[0][0].fill(0.5); return true; }
   });")

(deftest a-worklet-module-added-at-runtime-backs-a-custom-node-type
  (async done
    (let [offline (js/OfflineAudioContext. 1 128 44100)
          url (js/URL.createObjectURL (js/Blob. #js [dc-processor-source] #js {:type "application/javascript"}))
          r (rt/create-runtime offline
                               {:node-specs (assoc catalog/node-specs
                                                   :dc {:worklet-name "dc-test-processor"
                                                        :worklet-options {:numberOfInputs 0}
                                                        :inputs []
                                                        :outputs [:audio-out]
                                                        :params {}})})]
      (-> (rt/add-worklet-module! r url)
          (.then (fn [r']
                   (rt/mount! r' {:nodes {"dc" {:type "dc" :data {}}
                                          "out" {:type "out" :data {}}}
                                  :edges [{:source "dc" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
                   (.startRendering offline)))
          (.then (fn [buf]
                   (is (< (js/Math.abs (- 0.5 (aget (.getChannelData buf 0) 64))) 1e-6))
                   (done)))
          (.catch (fn [e] (is false (str e)) (done)))))))

(def level-processor-source
  "registerProcessor('level-test-processor', class extends AudioWorkletProcessor {
     constructor(options) { super(); this.level = options.processorOptions.level; }
     process(_inputs, outputs) { outputs[0][0].fill(this.level); return true; }
   });")

(deftest processor-options-come-from-node-data-named-in-the-spec
  (async done
    (let [offline (js/OfflineAudioContext. 2 128 44100)
          url (js/URL.createObjectURL (js/Blob. #js [level-processor-source] #js {:type "application/javascript"}))
          r (rt/create-runtime offline
                               {:node-specs (assoc catalog/node-specs
                                                   :level {:worklet-name "level-test-processor"
                                                           :worklet-options {:numberOfInputs 0}
                                                           :processor-options [:level]
                                                           :inputs []
                                                           :outputs [:audio-out]
                                                           :params {:level {:type :number :default 0.25}}})})
          merge-node (.createChannelMerger offline 2)]
      (-> (rt/add-worklet-module! r url)
          (.then (fn [r']
                   (rt/mount! r' {:nodes {"set" {:type "level" :data {:level 0.75}}
                                          "default" {:type "level" :data {}}}
                                  :edges []})
                   (.connect (rt/get-node r' "set") merge-node 0 0)
                   (.connect (rt/get-node r' "default") merge-node 0 1)
                   (.connect merge-node (.-destination offline))
                   (.startRendering offline)))
          (.then (fn [buf]
                   (is (= 0.75 (aget (.getChannelData buf 0) 64)) "value from node data")
                   (is (= 0.25 (aget (.getChannelData buf 1) 64)) "spec default when data omits it")
                   (done)))
          (.catch (fn [e] (is false (str e)) (done)))))))

(deftest mount-does-not-create-module-placeholder-nodes
  (let [offline (js/OfflineAudioContext. 1 128 44100)
        r (rt/create-runtime offline)
        flow {:nodes {"m" {:type "module" :data {}}
                      "out" {:type "out" :data {}}}
              :edges []}]
    (rt/mount! r flow)
    (is (nil? (rt/get-node r "m")))
    (is (some? (rt/get-node r "out")))))

(deftest unmount-clears-node-bookkeeping
  (let [offline (js/OfflineAudioContext. 2 128 44100)
        r (rt/create-runtime offline)]
    (rt/mount! r sine->out)
    (is (some? (rt/get-node r "o")))
    (rt/unmount! r)
    (is (nil? (rt/get-node r "o")))
    (is (nil? (rt/get-node r "out")))))

(deftest every-curve-is-bounded-and-odd
  ;; A WaveShaper curve maps [-1, 1] onto [-1, 1]. Leaving that range is a
  ;; gain blow-up; breaking odd symmetry flips the polarity of one half-wave
  ;; and adds DC. "soft-limit" sample i sits at x = 2i/(n-1) - 1, where
  ;; WaveShaper reads it; the older presets sit at 2i/n - 1.
  (doseq [curve-type (get-in catalog/node-specs [:dist :params :curve :options])]
    (testing curve-type
      (let [curve (rt/make-distortion-curve curve-type)
            n     (.-length curve)
            mirror (if (= "soft-limit" curve-type) (dec n) n)]
        (is (every? #(<= -1 % 1) (array-seq curve)) "stays within [-1, 1]")
        (is (every? (fn [i] (< (js/Math.abs (+ (aget curve i) (aget curve (- mirror i)))) 1e-6))
                    (range 1 mirror))
            "is odd: f(-x) = -f(x)")))))

(defn- reverb-peak
  "Renders a 220 Hz sine through a reverb created with `data`, after `setup!`
   runs on the mounted runtime. Returns the output peak."
  [data setup!]
  (let [offline (js/OfflineAudioContext. 1 4410 44100)
        r (rt/create-runtime offline)]
    (rt/mount! r {:nodes {"o" {:type "osc" :data {:frequency 220}}
                          "rv" {:type "reverb" :data data}
                          "out" {:type "out" :data {}}}
                  :edges [{:source "o" :sourceHandle "audio-out" :target "rv" :targetHandle "audio-in"}
                          {:source "rv" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
    (setup! r)
    (.then (.startRendering offline)
           (fn [buf]
             (let [ch (.getChannelData buf 0)]
               (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i)))))))))

(deftest reverb-normalize-applies-at-creation-and-on-change
  (async done
    (-> (js/Promise.all
         #js [(reverb-peak {:normalize true} identity)
              (reverb-peak {:normalize false} identity)
              (reverb-peak {:normalize true}
                           #(rt/set-param! % {:id "rv" :param :normalize :value false}))])
        (.then (fn [[normalized raw raw-after-change]]
                 (is (> (/ raw normalized) 5) "an unnormalized room IR is much louder")
                 (is (> (/ raw-after-change normalized) 5) "set-param! :normalize takes effect")
                 (done)))
        (.catch (fn [e] (is false (str e)) (done))))))

(deftest default-runtime-creates-catalog-nodes-pan3d-and-iir
  (let [r (rt/create-runtime (js/OfflineAudioContext. 2 128 44100))]
    (rt/create-node! r {:id "p" :type :pan3d :data {:positionX 2 :panningModel "HRTF"}})
    (rt/create-node! r {:id "i" :type :iir :data {}})
    (let [p (rt/get-node r "p")
          i (rt/get-node r "i")]
      (is (instance? js/PannerNode p))
      (is (instance? js/IIRFilterNode i))
      (is (= 2 (.. p -positionX -value)))
      (is (= "HRTF" (.-panningModel p)))
      (rt/set-param! r {:id "p" :param :distanceModel :value "linear"})
      (is (= "linear" (.-distanceModel p))))))

(deftest constructor-only-param-change-rebuilds-node-and-preserves-edges
  (async done
    (let [offline (js/OfflineAudioContext. 1 4410 44100)
          r (rt/create-runtime offline)]
      (rt/mount! r {:nodes {"o"   {:type "osc" :data {:frequency 220}}
                            "d"   {:type "dly" :data {:delayTime 0.01 :maxDelayTime 1}}
                            "sp"  {:type "split" :data {:numberOfOutputs 2}}
                            "out" {:type "out" :data {}}}
                    :edges [{:source "o" :sourceHandle "audio-out" :target "d" :targetHandle "audio-in"}
                            {:source "d" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
      (let [old-dly (rt/get-node r "d")
            old-sp  (rt/get-node r "sp")]
        (rt/set-param! r {:id "d" :param :maxDelayTime :value 4})
        (rt/set-param! r {:id "sp" :param :numberOfOutputs :value 4})
        (let [new-dly (rt/get-node r "d")
              new-sp  (rt/get-node r "sp")]
          (is (not (identical? old-dly new-dly)))
          (is (= 4 (.. new-dly -delayTime -maxValue)))
          (is (not (identical? old-sp new-sp)))
          (is (= 4 (.-numberOfOutputs new-sp)))))
      (.then (.startRendering offline)
             (fn [buf]
               (let [ch   (.getChannelData buf 0)
                     peak (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i))))]
                 (is (> peak 0.01) "rebuilt delay remains connected in the audio graph")
                 (done)))
             (fn [e] (is false (str e)) (done))))))

(deftest sampler-runs-on-generic-buffer-source-and-preserves-params-on-retrigger
  (async done
    (let [offline (js/OfflineAudioContext. 1 4410 44100)
          r       (rt/create-runtime offline)
          buf     (.createBuffer offline 1 4410 44100)]
      (.fill (.getChannelData buf 0) 0.5)
      (rt/mount! r {:nodes {"s"   {:type "sampler" :data {:loop true :loopStart 0.1 :loopEnd 0.8 :playbackRate 1.5}}
                            "out" {:type "out" :data {}}}
                    :edges [{:source "s" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
      (let [initial (rt/get-node r "s")]
        (is (instance? js/AudioBufferSourceNode initial))
        (is (true? (.-loop initial)))
        (is (= [0 0] [(.-loopStart initial) (.-loopEnd initial)]) "no buffer yet")
        (rt/set-param! r {:id "s" :param :buffer :value buf})
        (let [loaded (rt/get-node r "s")]
          (is (not (identical? initial loaded)))
          (is (true? (.-loop loaded)))
          (is (< (js/Math.abs (- 0.01 (.-loopStart loaded))) 1e-9))
          (is (< (js/Math.abs (- 0.08 (.-loopEnd loaded))) 1e-9))
          (rt/play-sample! r {:id "s"})
          (let [retriggered (rt/get-node r "s")]
            (is (not (identical? loaded retriggered)))
            (is (true? (.-loop retriggered)))
            (is (= 1.5 (.. retriggered -playbackRate -value))))))
      (.then (.startRendering offline)
             (fn [rendered]
               (let [ch   (.getChannelData rendered 0)
                     peak (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i))))]
                 (is (> peak 0.4) "retriggered sampler renders audio")
                 (done)))
             (fn [e] (is false (str e)) (done))))))

(deftest scheduled-hits-play-the-sampler-at-their-times
  (async done
    (let [rate    44100
          offline (js/OfflineAudioContext. 1 rate rate)
          r       (rt/create-runtime offline)
          click   (.createBuffer offline 1 64 rate)
          hits    [0.1 0.25 0.7]]
      (.fill (.getChannelData click 0) 1)
      (rt/mount! r {:nodes {"rate" {:type "const" :data {:offset 0}}
                            "s"    {:type "sampler" :data {:buffer click}}
                            "out"  {:type "out" :data {}}}
                    :edges [{:source "rate" :sourceHandle "audio-out" :target "s" :targetHandle "playbackRate"}
                            {:source "s" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
      (doseq [at hits] (rt/play-sample! r {:id "s" :at at}))
      (.then (.startRendering offline)
             (fn [rendered]
               (let [ch     (.getChannelData rendered 0)
                     onsets (filterv #(and (> (aget ch %) 0.5) (< (aget ch (dec %)) 0.5)) (range 1 rate))]
                 (is (= (count hits) (count onsets)))
                 (is (every? #(<= (js/Math.abs %) 1) (map #(- %1 (* rate %2)) onsets hits)))
                 (done)))
             (fn [e] (is false (str e)) (done))))))

(deftest sampler-loop-bounds-are-fractions-of-the-buffer
  (let [ctx (js/OfflineAudioContext. 1 128 44100)
        r   (rt/create-runtime ctx)
        buf (.createBuffer ctx 1 88200 44100)
        loop-state #(let [node (rt/get-node r "s")]
                      [(.-loop node) (.-loopStart node) (.-loopEnd node)])]
    (rt/create-node! r {:id "s" :type :sampler :data {:buffer buf}})
    (is (= [false 0 0] (loop-state)) "one-shot by default")
    (rt/set-param! r {:id "s" :param :loop :value true})
    (is (= [true 0 2] (loop-state)))
    (rt/set-param! r {:id "s" :param :loopStart :value 0.25})
    (rt/set-param! r {:id "s" :param :loopEnd :value 0.75})
    (is (= [true 0.5 1.5] (loop-state)))
    (rt/set-param! r {:id "s" :param :loopEnd :value 3})
    (is (= [true 0.5 2] (loop-state)) "clamped to the buffer")
    (rt/set-param! r {:id "s" :param :loop :value false})
    (is (= [false 0 0] (loop-state)))))

(deftest a-looping-sampler-sounds-past-its-buffer-until-the-next-hit-or-panic
  (async done
    (let [rate    44100
          offline (js/OfflineAudioContext. 1 rate rate)
          r       (rt/create-runtime offline)
          buf     (.createBuffer offline 1 441 rate)
          stopped (atom 0)]
      (.fill (.getChannelData buf 0) 0.25)
      (rt/mount! r {:nodes {"s"   {:type "sampler" :data {:buffer buf :loop true}}
                            "out" {:type "out" :data {}}}
                    :edges [{:source "s" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
      (rt/play-sample! r {:id "s" :at 0.5})
      (.then (.startRendering offline)
             (fn [rendered]
               (let [ch (.getChannelData rendered 0)]
                 (is (= [0.25 0.25 0.25] (mapv #(aget ch %) [11025 30000 44099]))
                     "one looping source at a time, before and after the hit")
                 (set! (.-stop (rt/get-node r "s")) #(swap! stopped inc))
                 (rt/panic! r)
                 (is (= 1 @stopped))
                 (done)))
             (fn [e] (is false (str e)) (done))))))

(deftest samplers-share-a-built-in-waveform
  (let [r (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))]
    (doseq [id ["a" "b"]]
      (rt/create-node! r {:id id :type :sampler :data {:buffer "closed-hat"}}))
    (let [buffer (.-buffer (rt/get-node r "a"))]
      (is (> (.-duration buffer) 0.1))
      (is (identical? buffer (.-buffer (rt/get-node r "b")))))))

(deftest cached-buffer-survives-destroy-and-recreate-as-on-undo
  (let [offline (js/OfflineAudioContext. 1 128 44100)
        r       (rt/create-runtime offline)
        buf     (.createBuffer offline 1 128 44100)]
    (rt/create-node! r {:id "s" :type :sampler :data {:loop true}})
    (rt/set-param! r {:id "s" :param :buffer :value buf})
    (rt/destroy-node! r "s")
    (rt/create-node! r {:id "s" :type :sampler :data {:loop true}})
    (is (identical? buf (.-buffer (rt/get-node r "s")))
        "recreated sampler restores cached buffer when app-db data omits :buffer")))

(deftest master-bus-is-shared-and-survives-out-destroy-and-reset
  (async done
    (let [offline (js/OfflineAudioContext. 1 2048 44100)
          r       (rt/create-runtime offline)
          bus     (rt/master-bus r)]
      (is (instance? js/GainNode bus))
      (is (= 1 (.-numberOfOutputs bus)))
      (rt/create-node! r {:id "out1" :type :out :data {}})
      (rt/create-node! r {:id "out2" :type :out :data {}})
      (is (identical? bus (rt/get-node r "out1")))
      (is (identical? bus (rt/get-node r "out2")))
      (rt/destroy-node! r "out1")
      (rt/reset-graph! r)
      (rt/set-master-gain! r 0.5)
      (rt/mount! r {:nodes {"c"   {:type :const :data {:offset 1.0}}
                            "out" {:type :out   :data {}}}
                    :edges [{:source "c" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})
      (.then (.startRendering offline)
             (fn [rendered]
               (let [ch   (.getChannelData rendered 0)
                     peak (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i))))]
                 (is (< (js/Math.abs (- peak 0.5)) 0.02))
                 (done)))
             (fn [e] (is false (str e)) (done))))))

(deftest a-midi-cc-node-rests-at-its-min
  (let [r (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))]
    (rt/create-node! r {:id "ranged" :type :midi-cc :data {:cc 74 :min 200 :max 8000 :curve "log"}})
    (rt/create-node! r {:id "legacy" :type :midi-cc :data {:cc 1}})
    (is (= 200 (.. (rt/get-node r "ranged") -offset -value)))
    (is (= 0 (.. (rt/get-node r "legacy") -offset -value)))))

(deftest a-midi-cc-node-has-a-source-per-controller
  (let [r       (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))
        source  #(rt/resolve-source-node r "cc" % :frequency)
        cutoff  {:handle :value-2 :cc 74 :min 200 :max 8000 :curve "log"}
        release {:handle :value-3 :cc 72 :min 0.1 :max 2 :curve "log"}]
    (rt/create-node! r {:id "cc" :type :midi-cc :data {:cc 1 :controls [cutoff]}})
    (let [main (source "value") second-source (source "value-2")]
      (is (not (identical? main second-source)))
      (is (= 200 (.. second-source -offset -value)))
      (rt/set-param! r {:id "cc" :param :controls :value [cutoff release]})
      (is (identical? second-source (source "value-2")) "a cable on it stays connected")
      (is (< (js/Math.abs (- 0.1 (.. (source "value-3") -offset -value))) 1e-6))
      (rt/set-param! r {:id "cc" :param :controls :value [release]})
      (is (= #{:value-3} (set (keys (.get (:aux-nodes r) "cc"))))))))

(deftest a-voice-added-later-finds-the-sample-of-its-node
  (let [ctx (js/OfflineAudioContext. 1 128 44100)
        r   (rt/create-runtime ctx)
        buf (.createBuffer ctx 1 64 44100)]
    (rt/create-node! r {:id "s#0" :type :sampler :data {}})
    (rt/set-param! r {:id "s#0" :param :buffer :value buf})
    (rt/reset-graph! r)
    (doseq [id ["s" "s#0" "s#3"]]
      (rt/create-node! r {:id id :type :sampler :data {}})
      (is (identical? buf (.-buffer (rt/get-node r id))) id))))

(deftest reset-graph-stops-its-sources
  (let [r       (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))
        stopped (atom 0)]
    (rt/create-node! r {:id "o" :type :osc :data {}})
    (let [osc (rt/get-node r "o")]
      (set! (.-stop osc) #(swap! stopped inc)))
    (rt/reset-graph! r)
    (is (= 1 @stopped))
    (is (not (rt/has-node? r "o")))))

(deftest reset-graph-posts-stop-to-worklet-ports
  (let [r      (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))
        posted (atom [])]
    (.set (:nodes r) "w" #js {:port #js {:postMessage #(swap! posted conj (.-stop %))}
                              :disconnect (fn [])})
    (rt/reset-graph! r)
    (is (= [true] @posted))))

(deftest a-midi-node-has-a-source-per-output-and-drops-them-with-it
  (let [r       (rt/create-runtime (js/OfflineAudioContext. 1 128 44100))
        outputs (get-in catalog/node-specs [:midi :cv-outputs])
        sources (fn [] (mapv #(rt/resolve-source-node r "m" (name %) "gain") outputs))
        stopped (atom 0)]
    (rt/create-node! r {:id "m" :type :midi :data {}})
    (let [created (sources)]
      (is (= (count outputs) (count (set created))))
      (is (every? #(zero? (.. % -offset -value)) created))
      (doseq [source created]
        (set! (.-stop source) #(swap! stopped inc)))
      (rt/panic! r)
      (is (= (count outputs) @stopped)))
    (reset! stopped 0)
    (rt/create-node! r {:id "m" :type :midi :data {}})
    (doseq [source (sources)]
      (set! (.-stop source) #(swap! stopped inc)))
    (rt/destroy-node! r "m")
    (is (= (count outputs) @stopped))))

(defn- render-aux
  "Renders output `handle` of a MIDI node after `drive!` runs on the runtime."
  [handle drive!]
  (let [ctx (js/OfflineAudioContext. 1 4800 48000)
        r   (rt/create-runtime ctx)]
    (rt/create-node! r {:id "m" :type :midi :data {}})
    (.connect (rt/resolve-source-node r "m" handle "gain") (.-destination ctx))
    (drive! r)
    (.then (.startRendering ctx) #(.getChannelData % 0))))

(deftest a-trigger-pulse-lasts-ten-milliseconds
  (async done
    (.then (render-aux "trig" #(rt/pulse-aux! % {:id "m" :aux-key :trig :at 0.02}))
           (fn [out]
             (is (= [0 1 1 0] (mapv #(aget out %) [959 960 1439 1441])))
             (done)))))

(deftest a-volt-per-octave-output-jumps-unless-given-a-glide
  (async done
    (.then (js/Promise.all
            #js [(render-aux "voct" #(rt/set-aux-param! % {:id "m" :aux-key :voct :value 1}))
                 (render-aux "voct" #(rt/set-aux-param! % {:id "m" :aux-key :voct :value 1 :tc 0.05}))])
           (fn [[jumped glided]]
             (is (= 1 (aget jumped 0)))
             (is (< 0.5 (aget glided 4799) 0.95))
             (done)))))

(deftest default-worklets-register-and-run-the-new-sources-and-effects
  (async done
    (let [ctx (js/OfflineAudioContext. 2 9600 48000)
          r   (rt/create-runtime ctx {:worklet-base "/base/resources/blzr/engine/worklets/"})]
      (-> (rt/register-worklets! r)
          (.then (fn [r]
                   (rt/mount! r {:nodes {"lfo"  {:type "lfo" :data {:shape "square" :rate 1}}
                                         "op"   {:type "fm-op" :data {}}
                                         "saws" {:type "supersaw" :data {}}
                                         "comb" {:type "comb" :data {}}
                                         "fold" {:type "wavefold" :data {:mode "triangle"}}
                                         "out"  {:type "out" :data {}}}
                                 :edges [{:source "lfo" :target "op" :targetHandle "pm"}
                                         {:source "op" :target "comb" :targetHandle "audio-in"}
                                         {:source "comb" :target "fold" :targetHandle "audio-in"}
                                         {:source "fold" :target "out" :targetHandle "audio-in"}
                                         {:source "saws" :target "out" :targetHandle "audio-in"}]})
                   (.startRendering ctx)))
          (.then (fn [buf]
                   (let [l (.getChannelData buf 0)
                         r (.getChannelData buf 1)]
                     (is (some #(> (js/Math.abs %) 0.1) (array-seq l)))
                     (is (some #(not= (aget l %) (aget r %)) (range (.-length l))) "the supersaw is stereo")
                   (done))
                 (fn [e] (is false (str e)) (done))))))))

(deftest default-worklets-register-and-run-adsr-into-mux
  (async done
    (let [ctx (js/OfflineAudioContext. 2 4800 48000)
          r   (rt/create-runtime ctx {:worklet-base "/base/resources/blzr/engine/worklets/"})]
      (-> (rt/register-worklets! r)
          (.then (fn [r]
                   (rt/mount! r {:nodes {"g"   {:type "const" :data {:offset 1}}
                                         "env" {:type "adsr" :data {:attack 0.001 :sustain 1 :shape "linear"}}
                                         "mux" {:type "mux" :data {:select 1}}
                                         "out" {:type "out" :data {}}}
                                 :edges [{:source "g" :target "env" :targetHandle "gate"}
                                         {:source "env" :target "mux" :targetHandle "in1"}
                                         {:source "mux" :target "out" :targetHandle "audio-in"}]})
                   (.startRendering ctx)))
          (.then (fn [buf]
                   (is (= [1 1] [(aget (.getChannelData buf 0) 2400) (aget (.getChannelData buf 1) 2400)]))
                   (done))
                 (fn [e] (is false (str e)) (done)))))))
