(ns blzr.engine.worklet.cmp-contract-node-test
  "What `:cmp` claims: the gate is 1 wherever the input is above
   threshold + hysteresis/2, 0 wherever it is below threshold − hysteresis/2,
   and keeps its value inside that band. The trigger is 1 for exactly
   round(length·sr/1000) frames from each rising edge of the gate, restarted
   by a new edge."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private sample-rate 48000)

(def ^:private processor
  (:class (h/load-processor
           (.readFileSync fs "resources/blzr/engine/worklets/comparator-processor.js" "utf8")
           {:sample-rate sample-rate})))

(def ^:private gen-case
  (gen/let [threshold (gen/double* {:min -1 :max 1 :NaN? false})
            hysteresis (gen/double* {:min 0 :max 0.5 :NaN? false})
            length (gen/one-of [(gen/elements [0 0.0625 0.5])
                              (gen/double* {:min 0 :max 20 :NaN? false})])
            frequency (gen/double* {:min 5 :max 2000 :NaN? false})
            noise (gen/double* {:min 0 :max 0.5 :NaN? false})
            seed gen/nat]
    {:threshold threshold :hysteresis hysteresis :length length
     :frequency frequency :noise noise :seed seed}))

(defn- input [{:keys [frequency noise seed]} n]
  (let [s (h/signal {:kind :sine :frequency frequency :sample-rate sample-rate} n)
        r (h/signal {:kind :noise :amplitude noise :seed seed} n)]
    (js/Float32Array.from (map + s r))))

(defn- gate-holds? [{:keys [threshold hysteresis]} ^js x ^js gate]
  (let [hi (js/Math.fround (+ threshold (* 0.5 hysteresis)))
        lo (js/Math.fround (- threshold (* 0.5 hysteresis)))]
    (every? (fn [i]
              (let [v (aget x i)
                    g (aget gate i)
                    prev (if (zero? i) 0 (aget gate (dec i)))]
                (cond (> v hi) (= g 1)
                      (< v lo) (= g 0)
                      :else (= g prev))))
            (range (.-length gate)))))

(defn- trigger-follows-edges? [{:keys [length]} ^js gate ^js trig]
  (let [frames (max 1 (js/Math.round (/ (* (js/Math.fround length) sample-rate) 1000)))
        n (.-length gate)
        expected (js/Float32Array. n)]
    (doseq [e (range n)
            :when (and (= 1 (aget gate e)) (or (zero? e) (zero? (aget gate (dec e)))))]
      (.fill expected 1 e (+ e frames)))
    (every? #(= (aget trig %) (aget expected %)) (range n))))

(defspec gate-and-trigger-follow-the-thresholds 100
  (prop/for-all [c gen-case]
    (let [n 8192
          x (input c n)
          [[gate] [trig]] (h/render processor {:frames n :inputs [[x]] :output-channels [1 1]
                                               :params (select-keys c [:threshold :hysteresis :length])})]
      (and (gate-holds? c x gate)
           (trigger-follows-edges? c gate trig)))))
