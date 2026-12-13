(ns blzr.engine.worklet.ladder-oracle
  "Small-signal magnitude responses of the analog ladders the `:ladder`
   worklet models, written from the literature and not from its code.
   Frequencies are ratios to the cutoff. Complex numbers are [re im].

   - Moog transistor ladder: four equal one-pole stages in a feedback loop,
     H_n(s) = G(s)^n / (1 + k G(s)^4), G(s) = 1 / (1 + s); it self-oscillates
     at k = 4 (Werner and McClellan, DAFx-20).
   - TB-303 diode ladder: Stinchcombe's linear model of the coupled stages,
     H(s) = 1 / (D(s) + k) with
     D(s) = s^4 + 6.727 s^3 + 14.142 s^2 + 9.514 s + 1
     (T. Stinchcombe, diode ladder pages on timstinchcombe.co.uk).")

(defn- c* [[a b] [c d]] [(- (* a c) (* b d)) (+ (* a d) (* b c))])
(defn- c+ [[a b] [c d]] [(+ a c) (+ b d)])
(defn- cinv [[a b]] (let [m (+ (* a a) (* b b))] [(/ a m) (/ (- b) m)]))
(defn- cdiv [[a b] [c d]]
  (let [m (+ (* c c) (* d d))]
    [(/ (+ (* a c) (* b d)) m) (/ (- (* b c) (* a d)) m)]))
(defn- cpow [z n] (reduce c* [1 0] (repeat n z)))
(defn- poly [coefficients s] (reduce (fn [acc c] (c+ (c* acc s) [c 0])) [0 0] coefficients))

(defn- log10 [x] #?(:clj (Math/log10 x) :cljs (js/Math.log10 x)))
(defn- pow [a b] #?(:clj (Math/pow a b) :cljs (js/Math.pow a b)))

(defn- power-db [[a b]] (* 10 (log10 (+ (* a a) (* b b)))))

(defn moog-db
  "Gain in dB of tap `n` (1–4) of the Moog ladder with feedback `k` at `x`."
  [{:keys [k n]} x]
  (let [g (cinv [1 x])]
    (power-db (c* (cpow g n) (cinv (c+ [1 0] (c* [k 0] (cpow g 4))))))))

(def ^:private tb303-scale (pow 2 0.25))

(defn tb303-db
  "Gain in dB of Stinchcombe's TB-303 diode ladder with feedback `k` at
   frequency ratio `x = f / fc` (where fc is the resonant frequency, k = 17).
   Optional `:hpf-ratio` (`f_hp / fc`) models the coupling-capacitor feedback
   highpass."
  [{:keys [k hpf-ratio]} x]
  (let [d (poly [1 6.72717132 14.14213562 9.51365692 1] [0 (* tb303-scale x)])
        hp (if (and hpf-ratio (pos? hpf-ratio))
             (cdiv [0 x] [hpf-ratio x])
             [1 0])]
    (power-db (cinv (c+ d (c* [k 0] hp))))))

(defn peak-ratio
  "The frequency ratio in [1/4, 4] where `response` (dB at a ratio) peaks,
   to one cent: a 25-cent scan, then a one-cent scan around its maximum."
  [response]
  (let [ratio #(Math/pow 2 (/ % 1200))
        coarse (apply max-key (comp response ratio) (range -2400 2401 25))]
    (ratio (apply max-key (comp response ratio) (range (- coarse 25) (+ coarse 26))))))
