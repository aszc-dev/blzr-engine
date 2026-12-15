(ns blzr.engine.worklet.korg35-oracle
  "Small-signal magnitude responses of the Korg35 (MS-20) Sallen-Key filter
   (T. Stinchcombe, A Study of the Korg MS10 & MS20 Filters; W. Pirkle AN-5),
   with s = j * (f / fc) and positive feedback k in [0, 2):

   D(s) = s^2 + (2 - k) s + 1
   H_lowpass(s)  = 1 / D(s)
   H_highpass(s) = s^2 / D(s)")

(defn- log10 [x] #?(:clj (Math/log10 x) :cljs (js/Math.log10 x)))

(defn- cdiv [[a b] [c d]]
  (let [m (+ (* c c) (* d d))]
    [(/ (+ (* a c) (* b d)) m) (/ (- (* b c) (* a d)) m)]))

(defn- power-db [[a b]]
  (let [p (+ (* a a) (* b b))]
    (if (pos? p) (* 10 (log10 p)) ##-Inf)))

(defn korg35-db
  "Gain in dB of Korg35 `mode` (\"lowpass\" or \"highpass\") with feedback `k`
   at frequency ratio `x = f / fc`."
  [{:keys [k mode]} x]
  (let [x2 (* x x)
        denom [(- 1 x2) (* (- 2 k) x)]
        num (case mode
              "lowpass"  [1 0]
              "highpass" [(- x2) 0])]
    (power-db (cdiv num denom))))
