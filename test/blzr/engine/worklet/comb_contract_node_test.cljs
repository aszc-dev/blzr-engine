(ns blzr.engine.worklet.comb-contract-node-test
  "What `:comb` claims: a resonance at the set frequency (an octave lower for
   negative feedback), stability at the feedback limits, high-frequency decay
   that grows with damping, and a dry signal at mix 0."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/comb-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private rates [44100 48000 96000])

(defn- render [sr params ^js input]
  (-> (h/render (processor sr) {:frames (.-length input) :inputs [[input]] :params params})
      ffirst
      (.subarray 0 (.-length input))))

(defn- impulse-response [sr params frames]
  (render sr params (h/signal {:kind :impulse} frames)))

(defn- cents [a b]
  (* 1200 (js/Math.log2 (/ a b))))

(defn- resonance-near
  "Frequency of the largest response within 60 cents of `f`."
  [ir f sr]
  (let [level #(h/magnitude-db ir (* f (js/Math.pow 2 (/ % 1200))) sr)]
    (loop [best 0 step 10 lo -60 hi 60]
      (let [best (apply max-key level (range lo (+ hi (/ step 2)) step))]
        (if (< step 0.5)
          (* f (js/Math.pow 2 (/ best 1200)))
          (recur best (/ step 5) (- best step) (+ best step)))))))

(deftest the-resonance-sits-on-the-frequency
  (doseq [sr rates
          f [80 220 997 2000 4000]
          damping [0 0.2 0.5]]
    (testing (str f " Hz at " sr ", damping " damping)
      (let [ir (impulse-response sr {:frequency f :damping damping :feedback 0.9} (quot sr 2))]
        (is (< (js/Math.abs (cents (resonance-near ir f sr) f)) 15))))))

(deftest detune-moves-the-resonance-in-cents
  (let [sr 48000
        ir (impulse-response sr {:frequency 220 :detune 1900} sr)
        f (* 220 (js/Math.pow 2 (/ 1900 1200)))]
    (is (< (js/Math.abs (cents (resonance-near ir f sr) f)) 15))))

(deftest negative-feedback-resonates-an-octave-lower
  (doseq [sr rates
          f [220 2000]]
    (testing (str f " Hz at " sr)
      (let [ir (impulse-response sr {:frequency f :feedback -0.9} sr)]
        (is (< (js/Math.abs (cents (resonance-near ir (/ f 2) sr) (/ f 2))) 15))
        (is (> (h/magnitude-db ir (/ f 2) sr) (+ 12 (h/magnitude-db ir f sr))))))))

(deftest the-loop-is-stable-at-the-feedback-limits
  (doseq [sr rates
          feedback [0.995 -0.995]
          damping [0 1]
          f [20 440 10000]]
    (testing (str f " Hz at " sr ", feedback " feedback ", damping " damping)
      (let [input (h/signal {:kind :noise :seed 9} (* 4 sr))
            _ (.fill input 0 sr)
            out (render sr {:frequency f :feedback feedback :damping damping} input)
            tail #(h/rms (.subarray out (* % sr) (* (inc %) sr)))]
        (is (h/finite? out))
        (is (<= (h/peak out) (/ 1 0.005)))
        (is (<= (tail 3) (tail 1)))))))

(defn- partial-after
  "Level of harmonic `k` against the fundamental, 0.1 s into the ring."
  [ir f k sr]
  (let [late (.subarray ir (quot sr 10) (quot sr 5))]
    (- (h/magnitude-db late (resonance-near late (* k f) sr) sr)
       (h/magnitude-db late (resonance-near late f sr) sr))))

(deftest damping-shortens-the-high-partials
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [levels (for [damping [0 0.25 0.5 0.75 1]]
                     (partial-after (impulse-response sr {:frequency 200 :feedback 0.99 :damping damping} sr)
                                    200 8 sr))]
        (is (apply > levels))
        (is (> (- (first levels) (last levels)) 20))))))

(deftest mix-zero-passes-the-input-through
  (doseq [sr rates]
    (let [input (h/signal {:kind :noise :seed 4} 4096)
          out (render sr {:mix 0 :feedback 0.99} input)]
      (is (= (vec input) (vec out))))))

(deftest a-pluck-rings-on-without-an-input
  (let [sr 48000
        out (first (first (h/render (processor sr)
                                    {:frames sr :inputs [[(h/signal {:kind :noise :seed 2} sr)]]
                                     :params {:frequency 220 :feedback 0.99} :disconnect-at 512})))]
    (is (> (h/rms (.subarray out 4800 9600)) 0.01))))
