(ns blzr.engine.dsp.periodic-wave)

(defn- sqrt [x] #?(:clj (Math/sqrt x) :cljs (js/Math.sqrt x)))

(defn rms-normalize
  [partials]
  (let [energy (reduce (fn [acc a]
                         (let [d (double a)]
                           (+ acc (* d d))))
                       0.0
                       partials)]
    (if (pos? energy)
      (let [scale (/ 1.0 (sqrt energy))]
        (mapv #(* (double %) scale) partials))
      (mapv double partials))))
