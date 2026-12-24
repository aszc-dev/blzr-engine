(ns blzr.engine.worklet.fm-op-oracle
  "The phase-modulation law `:fm-op` is checked against, independent of the
   processor: sin(wc t + I sin(wm t)) = sum over n of Jn(I) sin((wc + n wm) t).")

(defn bessel-j
  "Bessel function of the first kind, order `n` >= 0, from its power series.
   Accurate for x up to about 20."
  [n x]
  (let [half (/ x 2.0)
        first-term (reduce (fn [t k] (/ (* t half) k)) 1.0 (range 1 (inc n)))]
    (loop [k 1 term first-term total first-term]
      (if (< k 60)
        (let [term (/ (* term (- (* half half))) (* k (+ k n)))]
          (recur (inc k) term (+ total term)))
        total))))

(defn pm-sidebands
  "Amplitude by frequency of a sine carrier at `fc` phase-modulated by a sine
   at `fm` with `index` radians, negative frequencies folded back with their
   sign."
  [fc fm index]
  (let [orders (+ (int index) 12)]
    (-> (reduce (fn [bands n]
                  (let [f (+ fc (* n fm))
                        j (bessel-j (abs n) index)
                        j (if (and (neg? n) (odd? n)) (- j) j)]
                    (if (zero? f)
                      bands
                      (update bands (abs f) (fnil + 0.0) (if (neg? f) (- j) j)))))
                {}
                (range (- orders) (inc orders)))
        (update-vals abs))))
