(ns blzr.engine.worklet.vco-oracle
  "Spectra of the ideal waveforms the `:vco` worklet approximates, from their
   Fourier series and not from its code. Amplitudes are of the cosine or sine
   at harmonic k of a ±1 waveform.

   - saw 2φ − 1: 2/(πk);
   - pulse high for a share d of the cycle: 4 |sin(πkd)| / (πk), mean 2d − 1;
   - triangle: 8/(π²k²) at odd k;
   - sine carrier frequency-modulated by a sine, f·(1 + I·sin ωt): sidebands
     J_n(β) at f + n·f_m with β = I·f/f_m (Chowning 1973). Its phase starts
     at zero, so the carrier phase is offset by β.

   Aliasing of a naive waveform at f0 is the power of its harmonics above
   Nyquist, which fold back: total power minus the harmonics below it."
  (:require [clojure.math :refer [PI sin cos log10 sqrt floor]]))

(def ^:private pi PI)

(defn harmonic
  "Amplitude of harmonic `k` of `wave` (:saw :pulse :tri :sine :pwm-saw) with pulse
   width `pw`."
  [wave k pw]
  (case wave
    :saw (/ 2 (* pi k))
    :pulse (/ (* 4 (abs (sin (* pi k pw)))) (* pi k))
    :tri (if (odd? k) (/ 8 (* pi pi k k)) 0)
    :sine (if (= k 1) 1 0)
    :pwm-saw (let [om (* 2 pi k)
                   c  (cos (* om pw))
                   s  (sin (* om pw))
                   re (+ (/ (* (- (* 2 pw) 1) s) om) (/ (* 2 (- c 1)) (* om om)))
                   im (- (/ (+ 1 (* (- (* 2 pw) 1) c)) om) (/ (* 2 s) (* om om)))]
               (* 2 (sqrt (+ (* re re) (* im im)))))))

(defn mean [wave pw]
  (case wave
    :pulse (dec (* 2 pw))
    :pwm-saw (- (* pw pw) pw)
    0))

(defn- total-power [wave pw]
  (case wave
    :saw (/ 1 3)
    :pulse 1
    :tri (/ 1 3)
    :sine (/ 1 2)
    :pwm-saw (let [t (- (* 2 pw) 1)]
               (/ (+ (* t t t) 1) 6))))

(defn naive-alias-db
  "Power of the components a naive `wave` at `f0` folds below Nyquist, in dB
   relative to its total power."
  [wave f0 pw sample-rate]
  (let [tp (total-power wave pw)
        in-band (reduce + (* (mean wave pw) (mean wave pw))
                        (for [k (range 1 (inc (quot (/ sample-rate 2) f0)))
                              :let [a (harmonic wave k pw)]]
                          (/ (* a a) 2)))]
    (* 10 (log10 (/ (- tp in-band) tp)))))

(defn bessel-j
  "J_n(x) from its power series; exact to double precision for |x| < 20."
  [n x]
  (let [n (abs n)]
    (loop [k 0 term (/ (reduce * (repeat n (/ x 2))) (reduce * (range 1 (inc n)))) sum 0]
      (if (= k 80)
        sum
        (recur (inc k)
               (/ (* term -1 (/ x 2) (/ x 2)) (* (inc k) (+ (inc k) n)))
               (+ sum term))))))

(defn fm-sidebands
  "Map from frequency to amplitude of sin(2π∫f) for f = fc·(1 + I·sin 2πfm t),
   started at zero phase. Sidebands below zero fold onto their mirror with
   the opposite sign of their real part."
  [fc fm index]
  (let [beta (/ (* index fc) fm)
        offset [(cos beta) (sin beta)]
        c* (fn [[a b] [c d]] [(- (* a c) (* b d)) (+ (* a d) (* b c))])
        minus-i-pow (fn [n] ([[1 0] [0 -1] [-1 0] [0 1]] (mod n 4)))]
    (->> (for [n (range -60 61)
               :let [f (+ fc (* n fm))
                     j (* (bessel-j n beta) (if (and (neg? n) (odd? n)) -1 1))
                     [re im] (map #(* j %) (c* offset (minus-i-pow n)))]
               :when (not (zero? f))]
           [(abs f) (if (neg? f) [(- re) im] [re im])])
         (reduce (fn [m [f z]] (update m f (fnil #(mapv + % z) [0 0]))) {})
         (into {} (map (fn [[f [re im]]] [f (sqrt (+ (* re re) (* im im)))]))))))

(defn waveform
  "Value of the ideal `wave` at phase `p` in [0, 1); the triangle and sine
   rise through zero at p = 0."
  [wave p pw]
  (case wave
    :saw (dec (* 2 p))
    :pulse (if (< p pw) 1 -1)
    :tri (cond (< p 0.25) (* 4 p) (< p 0.75) (- 2 (* 4 p)) :else (- (* 4 p) 4))
    :sine (sin (* 2 pi p))
    :pwm-saw (if (< p pw) (dec (* 2 p)) 0)))

(defn synced-alias-db
  "Aliasing of a naive `wave` at `slave` Hz hard-synced to `master` Hz, in dB
   relative to its total power. Its Fourier series over one master period
   comes from `points` samples of the continuous waveform."
  [wave master slave sample-rate & {:keys [points] :or {points 65536}}]
  (let [values (double-array (for [m (range points)
                                   :let [p (* slave (/ m (* points master)))]]
                               (waveform wave (- p (floor p)) 0.5)))
        total (/ (reduce + (map #(* % %) values)) points)
        coefficient (fn [k]
                      (let [w (/ (* 2 pi k) points)]
                        (loop [m 0 re 0 im 0]
                          (if (< m points)
                            (let [x (aget values m)]
                              (recur (inc m) (+ re (* x (cos (* w m)))) (- im (* x (sin (* w m))))))
                            (/ (+ (* re re) (* im im)) (* points points))))))
        in-band (reduce + (coefficient 0)
                        (map #(* 2 (coefficient %)) (range 1 (inc (quot (/ sample-rate 2) master)))))]
    (* 10 (log10 (/ (- total in-band) total)))))
