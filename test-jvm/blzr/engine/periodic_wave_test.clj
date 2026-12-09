(ns blzr.engine.periodic-wave-test
  (:require [blzr.engine.dsp.periodic-wave :as pw]
            [clojure.test :refer [deftest is testing]]))

(defn- energy [xs]
  (reduce (fn [acc x] (+ acc (* x x))) 0.0 xs))

(defn- approx= [a b]
  (< (Math/abs (- (double a) (double b))) 1e-9))

(deftest rms-normalize-keeps-constant-energy-across-spectra
  (testing "pure sine keeps unit energy"
    (let [out (pw/rms-normalize [1 0 0 0])]
      (is (approx= 1.0 (energy out)))
      (is (approx= 1.0 (first out)))))

  (testing "dense harmonic and signed waves match unit energy and preserve signs"
    (let [saw (mapv (fn [n] (/ (if (odd? n) 1.0 -1.0) n)) (range 1 33))
          out (pw/rms-normalize saw)]
      (is (approx= 1.0 (energy out)))
      (is (every? true? (map (fn [a b] (= (neg? a) (neg? b))) saw out)))
      (is (approx= (/ (nth out 1) (nth out 0)) (/ (nth saw 1) (nth saw 0))))))

  (testing "scale invariance"
    (let [a (pw/rms-normalize [2.0 1.0 0.5])
          b (pw/rms-normalize [0.2 0.1 0.05])]
      (is (every? true? (map approx= a b)))))

  (testing "silence stays zero without NaN"
    (is (= [0.0 0.0 0.0] (pw/rms-normalize [0 0 0])))))
