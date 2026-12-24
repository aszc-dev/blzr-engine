(ns blzr.engine.worklet.adsr-oracle
  "Closed forms of the `:adsr` segments, in samples `k` counted from 1 at the
   first sample of a segment, for a segment time `t` in seconds at `sr`.

   Analog and exp attack are RC charging toward `T`, from level `y0`:
     y(k) = T − (T − y0)·((T − 1)/T)^(k/(t·sr)), ending at 1,
   with T = 1.75 (analog) or 1/0.99 (exp: full level is 99 % of the target).
   Their decay and release approach the target `l`:
     y(k) = l + (y0 − l)·q^(k/(t·sr)),
   with q = e⁻³ (analog, t = 3τ) or 0.01 (exp, t = ln 100·τ).

   Linear segments: attack y0 + k/(t·sr) up to 1; decay 1 − k·(1 − s)/(t·sr)
   down to s; release y0·(1 − k/(t·sr)) down to 0."
  (:require [clojure.math :refer [exp log pow ceil]]))

(def ^:private attack-target {:analog 1.75 :exp (/ 1 0.99)})

(def ^:private remaining {:analog (exp -3) :exp 0.01})

(defn attack [shape t sr y0 k]
  (let [x (/ k (* t sr))]
    (min 1 (if (= shape :linear)
             (+ y0 x)
             (let [target (attack-target shape)]
               (- target (* (- target y0) (pow (/ (- target 1) target) x))))))))

(defn attack-samples
  "Samples from level `y0` to full level."
  [shape t sr y0]
  (long (ceil (- (* t sr (if (= shape :linear)
                           (- 1 y0)
                           (let [target (attack-target shape)]
                             (/ (log (/ (- target y0) (- target 1)))
                                (log (/ target (- target 1)))))))
                 1e-6))))

(defn decay [shape t sr sustain k]
  (let [x (/ k (* t sr))]
    (if (= shape :linear)
      (max sustain (- 1 (* x (- 1 sustain))))
      (+ sustain (* (- 1 sustain) (pow (remaining shape) x))))))

(defn release [shape t sr y0 k]
  (let [x (/ k (* t sr))]
    (if (= shape :linear)
      (max 0 (* y0 (- 1 x)))
      (* y0 (pow (remaining shape) x)))))
