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
(defn- cpow [z n] (reduce c* [1 0] (repeat n z)))
(defn- poly [coefficients s] (reduce (fn [acc c] (c+ (c* acc s) [c 0])) [0 0] coefficients))

(defn- log10 [x] #?(:clj (Math/log10 x) :cljs (js/Math.log10 x)))

(defn- power-db [[a b]] (* 10 (log10 (+ (* a a) (* b b)))))

(defn moog-db
  "Gain in dB of tap `n` (1–4) of the Moog ladder with feedback `k` at `x`."
  [{:keys [k n]} x]
  (let [g (cinv [1 x])]
    (power-db (c* (cpow g n) (cinv (c+ [1 0] (c* [k 0] (cpow g 4))))))))

(defn tb303-db
  "Gain in dB of the TB-303 diode ladder with feedback `k` at `x`."
  [{:keys [k]} x]
  (power-db (cinv (c+ (poly [1 6.727 14.142 9.514 1] [0 x]) [k 0]))))

(defn peak-ratio
  "The frequency ratio in [1/4, 4] where `response` (dB at a ratio) peaks,
   to one cent: a 25-cent scan, then a one-cent scan around its maximum."
  [response]
  (let [ratio #(Math/pow 2 (/ % 1200))
        coarse (apply max-key (comp response ratio) (range -2400 2401 25))]
    (ratio (apply max-key (comp response ratio) (range (- coarse 25) (+ coarse 26))))))
