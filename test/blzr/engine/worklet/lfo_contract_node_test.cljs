(ns blzr.engine.worklet.lfo-contract-node-test
  "What `:lfo` claims: its rate at any sample rate, the seven shapes against
   their definitions, the phase offset and trigger reset, and the gated
   fade-in."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/lfo-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private rates [44100 48000 96000])

(defn- render
  [sr frames params & {:keys [shape gate trig seed] :or {shape "triangle" seed 3}}]
  (-> (h/render (processor sr) {:frames frames
                                :inputs [(when gate [gate]) (when trig [trig])]
                                :params params
                                :options {:shape shape :seed seed}})
      ffirst
      (.subarray 0 frames)))

(defn- close? [a b tolerance]
  (< (js/Math.abs (- a b)) tolerance))

(defn- level
  "A signal of `frames` samples that is 1 over [from, to) and 0 elsewhere."
  [frames from to]
  (doto (js/Float32Array. frames) (.fill 1 from to)))

(deftest rate-is-in-hertz-at-every-sample-rate
  (doseq [sr rates
          rate [0.5 5 50]]
    (testing (str sr " Hz, rate " rate)
      (let [out (render sr (* 8 sr) {:rate rate} :shape "sine")]
        (is (close? (/ (h/crossing-frequency out 0 sr) rate) 1 1e-3))))))

(def ^:private definitions
  {"sine"     #(js/Math.sin (* 2 js/Math.PI %))
   "triangle" #(cond (< % 0.25) (* 4 %) (< % 0.75) (- 2 (* 4 %)) :else (- (* 4 %) 4))
   "saw"      #(dec (* 2 %))
   "rev-saw"  #(- 1 (* 2 %))
   "square"   #(if (< % 0.5) 1 -1)})

(deftest periodic-shapes-follow-their-definitions
  (doseq [sr rates
          [shape f] definitions
          offset [0 0.3 1]]
    (testing (str shape " at " sr " Hz, phase " offset)
      (let [rate 4
            out (render sr sr {:rate rate :phase offset} :shape shape)]
        (doseq [cycles [0.05 0.3 0.6 0.9 2.4]
                :let [i (js/Math.round (/ (* cycles sr) rate))
                      p (mod (+ (/ (* i rate) sr) offset) 1)]]
          (is (close? (aget out i) (f p) 0.01) (str "after " cycles " cycles")))))))

(defn- at-cycle
  "The sample `position` cycles into a render at `rate`."
  [out sr rate position]
  (aget out (js/Math.round (/ (* position sr) rate))))

(deftest sample-and-hold-draws-one-value-per-cycle
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [rate 10
            out (render sr sr {:rate rate} :shape "s&h")
            held (for [k (range 9)]
                   (let [a (at-cycle out sr rate (+ k 0.1))]
                     (is (= a (at-cycle out sr rate (+ k 0.9))))
                     a))]
        (is (= 9 (count (distinct held))))
        (is (every? #(<= -1 % 1) held))))))

(deftest random-eases-between-the-sample-and-hold-values
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [rate 10
            points (render sr sr {:rate rate} :shape "s&h")
            out (render sr sr {:rate rate} :shape "random")]
        (doseq [k (range 8)
                :let [from (at-cycle points sr rate (+ k 0.5))
                      to (at-cycle points sr rate (+ k 1.5))]]
          (is (close? (at-cycle out sr rate (+ k 0.001)) from 0.01))
          (is (close? (at-cycle out sr rate (+ k 0.5)) (/ (+ from to) 2) 0.01)))
        (is (< (h/max-step out 0 sr) (* 2 js/Math.PI (/ rate sr))))))))

(deftest a-rising-trigger-restarts-the-cycle-at-the-phase
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [at (quot sr 3)
            trig (level sr at (+ at 100))
            out (render sr sr {:rate 2 :phase 0.25} :shape "saw" :trig trig)]
        (is (close? (aget out 0) -0.5 1e-6))
        (is (close? (aget out at) -0.5 1e-6))
        (is (close? (aget out (+ at (quot sr 8))) 0 1e-3) "it keeps running while the trigger stays high")))))

(deftest a-trigger-below-half-does-not-reset
  (let [sr 48000
        out (render sr sr {:rate 2} :trig (doto (js/Float32Array. sr) (.fill 0.4 1000 2000)))]
    (is (= (vec out) (vec (render sr sr {:rate 2}))))))

(deftest the-gate-fades-the-level-in
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [start (quot sr 10)
            gate (level (* 2 sr) start (* 2 start))
            out (render sr (* 2 sr) {:rate 50 :delay 1} :shape "square" :gate gate)
            envelope (fn [seconds] (js/Math.abs (aget out (+ start (js/Math.round (* seconds sr))))))]
        (is (zero? (h/peak (.subarray out 0 start))) "silent before the first gate")
        (is (close? (envelope 0.25) 0.25 1e-3))
        (is (close? (envelope 0.5) 0.5 1e-3) "the fade carries on after the gate drops")
        (is (close? (envelope 1.5) 1 1e-6))))))

(deftest a-new-gate-restarts-the-fade
  (let [sr 48000
        gate (level sr 0 100)
        _ (.fill gate 1 24000 24100)
        out (render sr sr {:rate 50 :delay 1} :shape "square" :gate gate)]
    (is (close? (js/Math.abs (aget out 23999)) 0.5 1e-3))
    (is (close? (js/Math.abs (aget out 24000)) 0 1e-3))))

(deftest the-level-is-full-without-a-gate-or-a-delay
  (let [sr 48000]
    (is (= 1 (h/peak (render sr sr {:rate 5 :delay 1} :shape "square"))))
    (is (= 1 (js/Math.abs (aget (render sr sr {:rate 5 :delay 1} :shape "square") 0))))
    (is (= 1 (js/Math.abs (aget (render sr sr {:rate 5} :shape "square" :gate (js/Float32Array. sr)) 0))))))
