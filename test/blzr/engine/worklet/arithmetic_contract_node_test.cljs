(ns blzr.engine.worklet.arithmetic-contract-node-test
  "What `:add` and `:mul` do beyond the catalog-wide invariants."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(defn- processor [file]
  (:class (h/load-processor (.readFileSync fs (str "resources/blzr/engine/worklets/" file) "utf8")
                            {:sample-rate 48000})))

(def ^:private add (processor "add-processor.js"))
(def ^:private mul (processor "mul-processor.js"))

(defn- render [proc inputs b]
  (ffirst (h/render proc {:frames 512 :inputs inputs :params {:b b}})))

(def ^:private signal (h/signal {:kind :sine :frequency 440 :sample-rate 48000 :amplitude 0.7} 512))

(deftest an-unconnected-add-input-yields-the-parameter
  (is (every? #(= (js/Math.fround 0.25) %) (render add [nil] 0.25)))
  (is (every? zero? (render add [nil] 0))))

(deftest add-and-mul-agree-with-the-arithmetic-at-their-shortcuts
  (testing "add with b = 0 passes the input through"
    (is (= (vec signal) (vec (render add [[signal]] 0)))))
  (testing "mul with b = 1 passes the input through, with b = 0 silences it"
    (is (= (vec signal) (vec (render mul [[signal]] 1))))
    (is (every? zero? (render mul [[signal]] 0))))
  (testing "a general b multiplies sample by sample"
    (let [out (render mul [[signal]] 0.5)]
      (is (every? true? (map #(< (js/Math.abs (- %1 (* 0.5 %2))) 1e-7) out signal))))))
