(ns blzr.engine.worklet.adsr-contract-node-test
  "What `:adsr` claims: every segment follows the law in
   `blzr.engine.worklet.adsr-oracle` at any sample rate; the level never leaves
   [0, 1]; a trigger restarts the attack from the sounding level; an unplugged
   gate releases; and the times and sustain level follow their signals."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.adsr-oracle :as oracle]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/adsr-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private shapes [:analog :exp :linear])

(def ^:private sample-rates [44100 48000 96000])

(def ^:private tolerance 2e-5)

(defn- high
  "A signal of `n` frames that is 1 inside the [from to) `spans`."
  [n & spans]
  (let [a (js/Float32Array. n)]
    (doseq [[from to] spans] (.fill a 1 from to))
    a))

(defn- render [sr shape params gate trig & [opts]]
  (ffirst (h/render (processor sr)
                    (merge {:frames (.-length (or gate trig))
                            :inputs [(when gate [gate]) (when trig [trig])]
                            :params params
                            :options {:shape (name shape)}}
                           opts))))

(defn- error
  "Largest deviation of `out` from `expected` of k = 1, 2 … over [from, to)."
  [^js out from to expected]
  (reduce (fn [m i] (max m (js/Math.abs (- (aget out i) (expected (- (inc i) from))))))
          0
          (range from to)))

(deftest segments-follow-the-documented-law
  (doseq [sr sample-rates
          shape shapes
          [a d s r] [[0.0005 0.0005 0.5 0.0005] [0.01 0.05 0.7 0.08] [0.1 0.2 0.0 0.15]]]
    (testing (str (name shape) " at " sr " Hz, " [a d s r])
      (let [peak (oracle/attack-samples shape a sr 0)
            off (+ peak (long (* 1.5 d sr)))
            n (+ off (long (* 1.5 r sr)))
            out (render sr shape {:attack a :decay d :sustain s :release r} (high n [0 off]) nil)
            level (aget out (dec off))]
        (is (= peak (long (js/Math.ceil (- (* a sr) 1e-6)))) "attack reaches 1 after `attack` seconds")
        (is (= 1 (aget out (dec peak))))
        (is (< (aget out (- peak 2)) 1))
        (is (< (error out 0 peak #(oracle/attack shape a sr 0 %)) tolerance))
        (is (< (error out peak off #(oracle/decay shape d sr s %)) tolerance))
        (is (< (error out off n #(oracle/release shape r sr level %)) tolerance))))))

(deftest release-reaches-exact-silence
  (doseq [shape shapes]
    (testing (name shape)
      (let [out (render 48000 shape {:attack 0.001 :decay 0.01 :release 0.01}
                        (high 48000 [0 4800]) nil)]
        (is (zero? (h/peak out 24000)))))))

(deftest a-trigger-restarts-the-attack-while-the-gate-stays-high
  (doseq [shape shapes]
    (testing (name shape)
      (let [sr 48000
            params {:attack 0.01 :decay 0.02 :sustain 0.3 :release 0.05}
            at 9600
            out (render sr shape params (high 19200 [0 19200]) (high 19200 [at (+ at 480)]))
            from (aget out (dec at))
            peak (+ at (oracle/attack-samples shape 0.01 sr from))]
        (is (< (js/Math.abs (- from 0.3)) 1e-3) "settled at sustain before the trigger")
        (is (< (error out at peak #(oracle/attack shape 0.01 sr from %)) tolerance))
        (is (= 1 (aget out (dec peak))))
        (is (< (error out peak 19200 #(oracle/decay shape 0.02 sr 0.3 %)) tolerance)
            "one restart per rising edge")))))

(deftest a-trigger-alone-plays-a-one-shot
  (doseq [shape shapes]
    (testing (name shape)
      (let [sr 48000
            peak (oracle/attack-samples shape 0.01 sr 0)
            out (render sr shape {:attack 0.01 :release 0.02} nil (high 4800 [0 48]))]
        (is (< (error out 0 peak #(oracle/attack shape 0.01 sr 0 %)) tolerance))
        (is (< (error out peak 4800 #(oracle/release shape 0.02 sr 1 %)) tolerance))))))

(defspec rapid-retriggers-stay-within-the-range 100
  (prop/for-all [shape (gen/elements shapes)
                 sr (gen/elements sample-rates)
                 attack (gen/double* {:min 0.0005 :max 0.02 :NaN? false})
                 sustain (gen/double* {:min 0 :max 1 :NaN? false})
                 gate-period (gen/choose 2 2000)
                 trig-period (gen/choose 2 500)]
    (let [n 8192
          square (fn [period]
                   (let [a (js/Float32Array. n)]
                     (dotimes [i n] (aset a i (if (< (mod i period) (quot period 2)) 1 0)))
                     a))
          out (render sr shape {:attack attack :decay 0.01 :sustain sustain :release 0.01}
                      (square gate-period) (square trig-period))]
      (every? #(<= 0 % 1) (array-seq out)))))

(deftest gate-hysteresis-ignores-levels-inside-the-band
  (let [gate (js/Float32Array. 4800)]
    (.fill gate 0.4 0 1200)
    (.fill gate 0.6 1200 2400)
    (.fill gate 0.3 2400 3600)
    (.fill gate 0.2 3600)
    (let [out (render 48000 :linear {:attack 0.001 :sustain 1 :release 0.001} gate nil)]
      (is (zero? (h/peak (.subarray out 0 1200))))
      (is (= 1 (aget out 3599)))
      (is (zero? (aget out 4799))))))

(deftest an-unplugged-gate-releases-to-zero
  (doseq [shape shapes]
    (testing (name shape)
      (let [sr 48000
            cut 4800
            out (render sr shape {:attack 0.001 :decay 0.01 :sustain 0.6 :release 0.02}
                        (high cut [0 cut]) nil {:frames 14400 :disconnect-at cut})
            at (* h/quantum (quot cut h/quantum))
            from (aget out (dec at))]
        (is (< (error out at (.-length out) #(oracle/release shape 0.02 sr from %)) tolerance))))))

(defn- steps
  "A parameter array of `n` frames that changes from `a` to `b` at `at`."
  [n at a b]
  (doto (js/Float32Array. n)
    (.fill a 0 at)
    (.fill b at)))

(deftest times-and-sustain-follow-their-signals
  (let [sr 48000
        k 240]
    (doseq [shape shapes]
      (testing (name shape)
        (let [out (render sr shape {:attack (steps 9600 k 0.02 0.01)} (high 9600 [0 9600]) nil)
              from (aget out (dec k))]
          (is (< (error out 0 k #(oracle/attack shape 0.02 sr 0 %)) tolerance))
          (is (< (error out k (+ k 100) #(oracle/attack shape 0.01 sr from %)) tolerance) "attack"))
        (let [peak (oracle/attack-samples shape 0.001 sr 0)
              gate (high 9600 [0 4800])
              slow (render sr shape {:attack 0.001 :decay 0.05 :sustain 0.2} gate nil)
              fast (render sr shape {:attack 0.001 :decay (steps 9600 (+ peak k) 0.05 0.01) :sustain 0.2} gate nil)]
          (is (< (aget fast (+ peak k 100)) (aget slow (+ peak k 100))) "decay"))
        (let [out (render sr shape {:attack 0.001 :decay 0.005 :sustain (steps 9600 4800 0.2 0.8)}
                          (high 9600 [0 9600]) nil)]
          (is (< (js/Math.abs (- 0.2 (aget out 4799))) 1e-3))
          (is (< (js/Math.abs (- 0.8 (aget out 9599))) 1e-3) "sustain"))
        (let [gate (high 9600 [0 2400])
              params {:attack 0.001 :decay 0.001 :sustain 1}
              slow (render sr shape (assoc params :release 0.1) gate nil)
              fast (render sr shape (assoc params :release (steps 9600 3000 0.1 0.01)) gate nil)]
          (is (= (aget slow 2999) (aget fast 2999)))
          (is (< (aget fast 3300) (aget slow 3300)) "release"))))))

(deftest the-shape-switches-on-a-message
  (let [sr 48000
        gate (high 4800 [0 4800])
        out (render sr :analog {:attack 0.01} gate nil {:messages [{:shape "linear"}]})]
    (is (< (error out 0 480 #(oracle/attack :linear 0.01 sr 0 %)) tolerance))))
