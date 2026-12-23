(ns blzr.engine.worklet.granular-contract-node-test
  "What `:granular` claims beyond the catalog-wide invariants."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.dsp.envelope :as envelope]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private processor
  (:class (h/load-processor
           (.readFileSync fs "resources/blzr/engine/worklets/granular-processor.js" "utf8")
           {:sample-rate 48000})))

(defn- posted-during [subscriptions]
  (let [posted (atom [])
        sample (h/signal {:kind :noise} 48000)]
    (h/render processor {:frames 48000 :inputs [] :output-channels [2]
                         :params {:density 50}
                         :on-post #(swap! posted conj (.-type %))
                         :messages (into [{:type "sample" :data sample :frames 48000}
                                          {:type "envelope" :table (envelope/tukey-envelope {})}]
                                         subscriptions)})
    @posted))

(deftest grain-positions-are-sent-only-while-subscribed
  (testing "nothing is posted, so nothing is allocated, without a listener"
    (is (empty? (posted-during []))))
  (testing "a listener receives positions"
    (is (seq (posted-during [{:type "subscribe" :key "grains"}]))))
  (testing "an unsubscribe ends them"
    (is (empty? (posted-during [{:type "subscribe" :key "grains"}
                                {:type "unsubscribe" :key "grains"}])))))

(deftest uncorrelated-grains-keep-the-source-level
  (testing "with scan spray, the left channel holds the source RMS times the centre pan, sqrt 1/2, once grains overlap"
    (let [sr 48000
          sample (h/signal {:kind :noise :seed 7} (* 2 sr))
          table (envelope/tukey-envelope {})
          expected (* (h/rms sample) js/Math.SQRT1_2)]
      (doseq [[density grain-ms] [[50 80] [100 100] [200 200] [100 500]]
              :let [left (ffirst (h/render processor
                                           {:frames (* 4 sr) :inputs [] :output-channels [2]
                                            :params {:density density :grainMs grain-ms :scanSpray 0.5}
                                            :messages [{:type "sample" :data sample :frames (.-length sample)}
                                                       {:type "envelope" :table table}]}))
                    level-db (* 20 (js/Math.log10 (/ (h/rms left sr) expected)))]]
        (is (<= (js/Math.abs level-db) 0.5)
            (str "density " density ", grain " grain-ms " ms: " (.toFixed level-db 2) " dB"))))))

(defn- correlation [^js a ^js b from]
  (loop [i from ab 0 aa 0 bb 0]
    (if (< i (.-length a))
      (let [x (aget a i) y (aget b i)]
        (recur (inc i) (+ ab (* x y)) (+ aa (* x x)) (+ bb (* y y))))
      (/ ab (js/Math.sqrt (* aa bb))))))

(deftest stereo-width-grows-linearly-with-pan-spray
  (testing "1 - L/R correlation of uncorrelated grains is panSpray times its full value, 1 - pi/4"
    (let [sr 48000
          sample (h/signal {:kind :noise :seed 7} (* 2 sr))
          full-width (- 1 (/ js/Math.PI 4))]
      (doseq [pan-spray [0.25 0.5 0.75 1]
              :let [[[left right]] (h/render processor
                                             {:frames (* 8 sr) :inputs [] :output-channels [2]
                                              :params {:density 100 :grainMs 80 :scanSpray 0.5 :panSpray pan-spray}
                                              :messages [{:type "sample" :data sample :frames (.-length sample)}
                                                         {:type "envelope" :table (envelope/tukey-envelope {})}]})
                    width (- 1 (correlation left right sr))]]
        (is (<= (js/Math.abs (- width (* pan-spray full-width))) 0.02)
            (str "pan spray " pan-spray ": width " (.toFixed width 3)))))))

(deftest a-mono-output-holds-the-grains-instead-of-their-right-channel
  (let [sample (h/signal {:kind :noise :seed 7} 48000)
        render (fn [channels]
                 (first (h/render processor {:frames 24000 :inputs [] :output-channels [channels]
                                             :params {:density 50}
                                             :options {:seed 5}
                                             :messages [{:type "sample" :data sample :frames 48000}
                                                        {:type "envelope" :table (envelope/tukey-envelope {})}]})))
        [mono] (render 1)
        [left right] (render 2)]
    (is (= (vec mono) (vec left)))
    (is (= (vec left) (vec right)))))
