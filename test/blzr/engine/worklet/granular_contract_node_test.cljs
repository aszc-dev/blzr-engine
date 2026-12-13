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
