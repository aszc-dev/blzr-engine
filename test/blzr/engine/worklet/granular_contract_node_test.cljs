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
