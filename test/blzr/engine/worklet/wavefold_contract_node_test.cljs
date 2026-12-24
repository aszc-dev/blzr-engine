(ns blzr.engine.worklet.wavefold-contract-node-test
  "What `:wavefold` claims: silence stays silent at any bias, drive adds
   harmonics, bias adds even ones, mix 0 returns the input (16 samples late in
   the oversampled modes), the output stays within ±1 and the folders alias
   less than a fold at the base rate."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/wavefold-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private rates [44100 48000 96000])
(def ^:private modes ["sine" "triangle" "crush"])
(def ^:private folders ["sine" "triangle"])

(defn- render [sr mode params ^js input]
  (-> (h/render (processor sr) {:frames (.-length input) :inputs [[input]] :params params
                                :options {:mode mode}})
      ffirst
      (.subarray 0 (.-length input))))

(defn- amplitude [^js a f sr]
  (/ (* 2 (js/Math.pow 10 (/ (h/magnitude-db a f sr) 20))) (.-length a)))

(defn- settled
  "One second of output after one second of settling, for a sine at `f0`."
  [sr mode params f0 level]
  (.subarray (render sr mode params (h/signal {:kind :sine :frequency f0 :amplitude level :sample-rate sr} (* 2 sr)))
             sr))

(defn- harmonics-db
  "Power of the given harmonics against the fundamental."
  [out f0 sr ks]
  (* 10 (js/Math.log10 (/ (reduce + (map #(js/Math.pow (amplitude out (* % f0) sr) 2) ks))
                          (js/Math.pow (amplitude out f0 sr) 2)))))

(deftest silence-stays-silent-at-any-bias
  (doseq [sr rates
          mode modes
          bias [-1 -0.3 0.3 1]
          drive [1 7 16]]
    (testing (str mode " at " sr ", bias " bias ", drive " drive)
      (is (zero? (h/peak (render sr mode {:bias bias :drive drive} (js/Float32Array. 4096))))))))

(deftest drive-adds-harmonics
  (doseq [sr rates
          [mode level] [["sine" 0.5] ["triangle" 0.5] ["crush" 0.8]]]
    (testing (str mode " at " sr)
      (let [thd #(harmonics-db (settled sr mode {:drive %} 200 level) 200 sr (range 2 40))]
        (is (< (thd 1) -20))
        (is (> (thd 8) (+ (thd 1) 10)))))))

(deftest bias-adds-even-harmonics
  (doseq [sr rates
          mode folders]
    (testing (str mode " at " sr)
      (let [even #(harmonics-db (settled sr mode {:drive 3 :bias %} 200 0.8) 200 sr [2 4 6])]
        (is (< (even 0) -60))
        (is (> (even 0.5) -20))))))

(deftest the-signal-leaves-no-dc
  (doseq [sr rates
          mode folders]
    (let [out (settled sr mode {:drive 2 :bias 0.6} 200 0.8)]
      (is (< (js/Math.abs (h/mean out)) 1e-3) (str mode " at " sr)))))

(deftest mix-zero-returns-the-input
  (doseq [sr rates
          [mode latency] [["sine" 16] ["triangle" 16] ["crush" 0]]]
    (testing (str mode " at " sr)
      (let [input (h/signal {:kind :noise :seed 6} 4096)
            out (render sr mode {:mix 0 :drive 9 :bias 0.4} input)]
        (is (every? zero? (.subarray out 0 latency)))
        (is (= (vec (.subarray input 0 (- 4096 latency))) (vec (.subarray out latency))))))))

(deftest the-output-stays-within-full-scale
  (doseq [sr rates
          mode modes
          kind [:square :noise :dc]
          drive [1 3 16]
          bias [-1 0 1]]
    (testing (str mode " at " sr ", " kind ", drive " drive ", bias " bias)
      (is (<= (h/peak (render sr mode {:drive drive :bias bias}
                              (h/signal {:kind kind :frequency 1234 :sample-rate sr} 8192)))
              1)))))

(deftest oversampling-lowers-aliasing
  (doseq [sr [44100 48000]]
    (let [f0 5003
          alias-power (fn [out]
                        (- (js/Math.pow (h/rms out) 2)
                           (reduce + (for [k (range 1 (js/Math.ceil (/ sr 2 f0)))]
                                       (/ (js/Math.pow (amplitude out (* k f0) sr) 2) 2)))))
          naive (js/Float32Array. sr)]
      (dotimes [i sr] (aset naive i (js/Math.sin (* 12 0.9 (js/Math.sin (/ (* 2 js/Math.PI f0 i) sr))))))
      (is (< (alias-power (settled sr "sine" {:drive 12} f0 0.9))
             (/ (alias-power naive) 10))
          (str sr " Hz")))))

(deftest crush-holds-and-quantises
  (let [sr 48000
        out (render sr "crush" {:drive 16} (h/signal {:kind :sine :frequency 100 :sample-rate sr} 4096))
        changes (count (filter #(> (js/Math.abs (- (aget out %) (aget out (dec %)))) 0.01) (range 1 4096)))]
    (is (< changes (/ 4096 200)) "a 187.5 Hz hold at drive 16")))
