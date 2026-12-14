(ns blzr.engine.worklet.slew-contract-node-test
  "What `:slew` claims: a step follows the one-pole response
   y[n] = 1 − e^(−(n+1)/(τ·sr)) with the rise or the fall time constant,
   for either sign; with equal times it is linear, so it obeys
   superposition; an unplugged input falls to zero."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/slew-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private tolerance 1e-6)

(defn- render [sr params input & [opts]]
  (ffirst (h/render (processor sr) (merge {:frames (.-length input) :inputs [[input]] :params params}
                                          opts))))

(defn- step-error
  "Largest deviation from the closed-form step from `from` to `to`."
  [sr tau ^js out start from to]
  (let [c (js/Math.exp (/ -1 (* tau sr)))]
    (apply max (for [k (range (- (.-length out) start))]
                 (js/Math.abs (- (aget out (+ start k))
                                 (+ to (* (- from to) (js/Math.pow c (inc k))))))))))

(deftest steps-follow-the-one-pole-response
  (doseq [sr [44100 96000]
          [rise fall] [[0.001 0.01] [0.01 0.001] [0.05 0.5]]
          level [1 -1 0.3]
          :let [up (js/Math.round (* 8 (max rise fall) sr))
                input (doto (js/Float32Array. (* 2 up)) (.fill level 0 up))
                out (render sr {:rise rise :fall fall} input)
                rising? (pos? level)]]
    (testing (str "sr " sr ", rise " rise ", fall " fall ", level " level)
      (is (< (step-error sr (if rising? rise fall) (.subarray out 0 up) 0 0 level) tolerance))
      (is (< (step-error sr (if rising? fall rise) out up (aget out (dec up)) 0) tolerance)))))

(defspec equal-times-obey-superposition 100
  (prop/for-all [tau (gen/fmap #(js/Math.pow 10 %) (gen/double* {:min -4 :max 0 :NaN? false}))
                 seed-a gen/nat
                 seed-b gen/nat]
    (let [n 4096
          a (h/signal {:kind :noise :seed (inc seed-a)} n)
          b (h/signal {:kind :sine :frequency (+ 20 (mod seed-b 2000)) :sample-rate 48000 :amplitude 0.5} n)
          ab (js/Float32Array.from (map + a b))
          params {:rise tau :fall tau}
          ya (render 48000 params a)
          yb (render 48000 params b)
          yab (render 48000 params ab)]
      (every? #(< (js/Math.abs (- (aget yab %) (aget ya %) (aget yb %))) 1e-5) (range n)))))

(deftest an-unplugged-input-falls-to-zero
  (let [sr 48000
        fall 0.02
        input (doto (js/Float32Array. 8192) (.fill 1))
        out (render sr {:rise 0.0001 :fall fall} input {:frames 16384 :disconnect-at 8192})]
    (is (< (step-error sr fall out 8192 (aget out 8191) 0) tolerance))))
