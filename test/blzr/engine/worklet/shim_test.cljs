(ns blzr.engine.worklet.shim-test
  (:require [cljs.test :refer [deftest is async]]
            [blzr.engine.catalog :as catalog]
            [blzr.engine.worklet.harness :as h]))

(def ^:private sr 48000)
(def ^:private frames 4096)
(def ^:private source-url "/worklets/ladder-processor.js")

(defn- cutoff-sweep []
  (let [a (js/Float32Array. frames)]
    (dotimes [i frames]
      (aset a i (* 100 (js/Math.pow 80 (/ i frames)))))
    a))

(defn- chrome-render
  "Renders the ladder in an OfflineAudioContext. The cutoff arrives as an
   audio signal on a zero-valued AudioParam, so the processor sees a-rate
   arrays exactly equal to `cutoff`."
  [input cutoff]
  (let [ctx (js/OfflineAudioContext. 4 frames sr)
        options (assoc (get-in catalog/node-specs [:ladder :worklet-options])
                       :processorOptions {:mode "transistor"})
        source-of (fn [samples]
                    (let [buf (.createBuffer ctx 1 frames sr)]
                      (.copyToChannel buf samples 0)
                      (doto (.createBufferSource ctx) (aset "buffer" buf))))]
    (-> (.addModule (.-audioWorklet ctx) source-url)
        (.then (fn []
                 (let [node (js/AudioWorkletNode. ctx "ladder-processor" (clj->js options))
                       params (.-parameters node)
                       merger (.createChannelMerger ctx 4)
                       in-src (source-of input)
                       cutoff-src (source-of cutoff)]
                   (set! (.-value (.get params "frequency")) 0)
                   (set! (.-value (.get params "resonance")) 0.9)
                   (.connect cutoff-src (.get params "frequency"))
                   (.connect in-src node)
                   (dotimes [o 4] (.connect node merger o o))
                   (.connect merger (.-destination ctx))
                   (.start in-src 0)
                   (.start cutoff-src 0)
                   (.startRendering ctx))))
        (.then (fn [buf] (mapv #(.getChannelData buf %) (range 4)))))))

(defn- shim-render [source input cutoff]
  (let [{:keys [class]} (h/load-processor source {:sample-rate sr})]
    (mapv first (h/render class {:frames frames
                                 :inputs [[input]]
                                 :options {:mode "transistor"}
                                 :output-channels [1 1 1 1]
                                 :params {:frequency cutoff :resonance 0.9}}))))

(defn- max-difference [a b]
  (reduce max 0 (map #(js/Math.abs (- %1 %2)) (array-seq a) (array-seq b))))

(deftest the-node-shim-renders-what-chrome-renders
  (async done
    (let [input (h/signal {:kind :noise :amplitude 0.5 :seed 7} frames)
          cutoff (cutoff-sweep)]
      (-> (js/Promise.all #js [(chrome-render input cutoff)
                               (.then (js/fetch source-url) #(.text %))])
          (.then (fn [[chrome source]]
                   (let [shim (shim-render source input cutoff)]
                     (is (pos? (h/peak (first chrome))))
                     (doseq [o (range 4)]
                       (is (< (max-difference (chrome o) (shim o)) 1e-6) (str "output " o))))
                   (done)))
          (.catch (fn [e] (is (nil? e)) (done)))))))
