(ns blzr.engine.worklet.svf-oracle
  "Small-signal magnitude responses of the analog 2-pole state variable filter
   (Zavalishin, The Art of VA Filter Design; Oberheim SEM), written from the
   continuous-time transfer functions with s = j * (f / fc) and damping 2R:

   D(s) = s^2 + 2R s + 1
   H_lp(s)    = 1 / D(s)
   H_hp(s)    = s^2 / D(s)
   H_bp(s)    = s / D(s)
   H_notch(s) = (s^2 + 1) / D(s)")

(defn- log10 [x] #?(:clj (Math/log10 x) :cljs (js/Math.log10 x)))

(defn- cdiv [[a b] [c d]]
  (let [m (+ (* c c) (* d d))]
    [(/ (+ (* a c) (* b d)) m) (/ (- (* b c) (* a d)) m)]))

(defn- power-db [[a b]]
  (let [p (+ (* a a) (* b b))]
    (if (pos? p) (* 10 (log10 p)) ##-Inf)))

(defn svf-db
  "Gain in dB of `:lp`, `:hp`, `:bp` or `:notch` at frequency ratio `x = f / fc`."
  [{:keys [two-r output]} x]
  (let [x2 (* x x)
        denom [(- 1 x2) (* two-r x)]
        num (case output
              :lp    [1 0]
              :hp    [(- x2) 0]
              :bp    [0 x]
              :notch [(- 1 x2) 0])]
    (power-db (cdiv num denom))))
