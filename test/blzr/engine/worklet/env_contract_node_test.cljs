(ns blzr.engine.worklet.env-contract-node-test
  "What `:env` claims: attack and release are one-pole time constants, so a
   step takes ln 9 of them from 10 % to 90 %, and an unplugged input releases
   to zero with the release time constant."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/env-follow-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private claims
  {:rise-per-time-constant (js/Math.log 9)
   :tolerance 0.01})

(defn- first-frame [pred ^js a from]
  (some #(when (pred (aget a %)) %) (range from (.-length a))))

(defn- step-render [sr attack release {:keys [unplug?]}]
  (let [high (js/Math.round (* 6 attack sr))
        frames (js/Math.ceil (+ high (* 6 release sr)))
        input (doto (js/Float32Array. frames) (.fill 1 0 high))]
    {:high high
     :out (ffirst (h/render (processor sr)
                            (cond-> {:frames frames :inputs [[input]]
                                     :params {:attack attack :release release}}
                              unplug? (assoc :disconnect-at high))))}))

(defn- ten-to-ninety [^js out from rising?]
  (let [[a b] (if rising? [0.1 0.9] [0.9 0.1])
        crossed #(if rising? (>= %2 %1) (<= %2 %1))]
    (- (first-frame #(crossed b %) out from) (first-frame #(crossed a %) out from))))

(defn- within? [measured expected]
  (<= (js/Math.abs (- measured expected)) (* (claims :tolerance) expected)))

(deftest attack-and-release-are-time-constants
  (doseq [sr [44100 96000]
          [attack release] [[0.001 0.01] [0.005 0.05] [0.1 1]]
          :let [{:keys [high out]} (step-render sr attack release {})
                expected #(* (claims :rise-per-time-constant) % sr)]]
    (testing (str "sr " sr ", attack " attack ", release " release)
      (is (within? (ten-to-ninety out 0 true) (expected attack)))
      (is (within? (ten-to-ninety out high false) (expected release))))))

(deftest unplugged-input-releases-to-zero
  (doseq [sr [48000]
          [attack release] [[0.005 0.05] [0.01 1]]
          :let [{:keys [high out]} (step-render sr attack release {:unplug? true})
                start (* 128 (quot high 128))
                level (aget out (dec start))]]
    (testing (str "attack " attack ", release " release)
      (is (within? (aget out (+ start (js/Math.round (* release sr)))) (* level (js/Math.exp -1))))
      (is (< (aget out (dec (.-length out))) (* 0.01 level))))))
