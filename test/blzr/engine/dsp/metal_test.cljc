(ns blzr.engine.dsp.metal-test
  (:require [blzr.engine.dsp.metal :as metal]
            [blzr.engine.dsp.metal-shapes :refer [shapes]]
            [clojure.test :refer [deftest is testing]]))

(defn- rms [samples]
  (Math/sqrt (/ (transduce (map #(* % %)) + samples) (count samples))))

(defn- magnitude [samples sample-rate frequency]
  (let [step (/ (* 2 Math/PI frequency) sample-rate)
        sum  (fn [f] (transduce (map-indexed (fn [i x] (* x (f (* step i))))) + samples))]
    (Math/hypot (sum #(Math/cos %)) (sum #(Math/sin %)))))

(deftest every-waveform-is-a-repeatable-decaying-hit
  (doseq [shape metal/names]
    (testing shape
      (let [samples (vec (:samples (metal/waveform shape)))
            tenth   (quot (count samples) 10)]
        (is (= samples (vec (:samples (metal/waveform shape)))) "every hit is the same")
        (is (every? #(<= -1 % 1) samples))
        (is (> (rms (subvec samples 0 tenth)) 0.1))
        (is (< (rms (subvec samples (* 9 tenth))) (* 0.1 (rms (subvec samples 0 tenth)))))))))

(deftest the-loudest-resonance-keeps-its-pitch
  (doseq [shape ["open-hat" "crash" "ride"]]
    (testing shape
      (let [{:keys [sample-rate samples]} (metal/waveform shape)
            resonance (first (apply max-key second (:lines (shapes shape))))
            near      (fn [centre]
                        (reduce max (map #(magnitude samples sample-rate (+ centre %)) (range -6 7 2))))
            elsewhere (map #(near (* resonance %)) [0.85 0.91 0.97 1.03 1.09 1.15])]
        (is (> (near resonance) (* 2 (/ (reduce + elsewhere) 6))))))))

(deftest unknown-waveforms-are-nil
  (is (nil? (metal/waveform "gong"))))
