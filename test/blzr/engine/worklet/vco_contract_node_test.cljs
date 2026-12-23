(ns blzr.engine.worklet.vco-contract-node-test
  "What `:vco` claims, checked against the Fourier series and FM sidebands in
   `vco-oracle`: harmonics and means of each waveform; aliasing at least
   13 dB (10 dB for the triangle) under the naive waveform's, 12 dB when
   synced; through-zero FM that integrates the instantaneous frequency
   exactly and, run backwards, mirrors the waveform; hard sync that locks to
   the master's period. At a constant frequency, forward, backward or synced,
   saw, pulse and triangle stay within ±1: the two-point corrections filter
   the naive waveform with a non-negative kernel. Outputs lag the phase by one sample (polyBLEP latency)."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.harness :as h]
            [blzr.engine.worklet.vco-oracle :as oracle]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/vco-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private waves [:saw :pulse :tri :sine :pwm-saw])

(defn- render
  "The five outputs, keyed by wave."
  [sr frames params & {:keys [fm sync]}]
  (zipmap waves
          (map #(.subarray (first %) 0 frames)
               (h/render (processor sr) {:frames frames
                                         :inputs [(when fm [fm]) (when sync [sync])]
                                         :params params
                                         :output-channels [1 1 1 1 1]}))))

(def ^:private settle 1024)

(defn- amplitude
  "Amplitude of the component of `a` at `f` over [settle, end)."
  [^js a f sr]
  (let [w (/ (* 2 js/Math.PI f) sr)]
    (loop [i settle re 0 im 0]
      (if (< i (.-length a))
        (let [x (aget a i)]
          (recur (inc i) (+ re (* x (js/Math.cos (* w i)))) (- im (* x (js/Math.sin (* w i))))))
        (/ (* 2 (js/Math.hypot re im)) (- (.-length a) settle))))))

(defn- alias-db
  "Power of `a` outside DC and the harmonics of `f0` below Nyquist, relative
   to its total power. Exact when the window holds whole periods of `f0`."
  [^js a f0 sr]
  (let [total (js/Math.pow (h/rms a settle) 2)
        dc (h/mean a settle)
        harmonics (reduce + (for [k (range 1 (inc (quot (/ sr 2) f0)))]
                              (/ (js/Math.pow (amplitude a (* k f0) sr) 2) 2)))]
    (* 10 (js/Math.log10 (/ (max 1e-30 (- total harmonics (* dc dc))) total)))))

(def ^:private one-second 48000)

(defn- max-deviation
  "Largest |a[i] − b[i + shift]| over i in [from, to)."
  [^js a ^js b shift from to]
  (reduce (fn [m i] (max m (js/Math.abs (- (aget a i) (aget b (+ i shift)))))) 0 (range from to)))

(defn- whole-seconds
  "Frames that hold one second after the settling window: whole periods of
   any integer frequency."
  [sr]
  (+ settle sr))

(deftest harmonics-follow-the-fourier-series
  (doseq [sr [44100 48000]
          f0 [55 441 1001]
          pw [0.5 0.25 0.1]
          :let [out (render sr (whole-seconds sr) {:frequency f0 :pw pw})]
          wave waves
          k (range 1 (inc (quot (/ sr 8) f0)))
          :let [want (oracle/harmonic wave k pw)]
          :when (> want 1e-3)]
    (testing (str "sr " sr ", f0 " f0 ", pw " pw ", " wave " harmonic " k)
      (is (< (js/Math.abs (* 20 (js/Math.log10 (/ (amplitude (out wave) (* k f0) sr) want)))) 0.5)))))

(deftest detune-transposes-in-cents
  (doseq [cents [-1200 -100 700 2400]
          :let [sr one-second
                sine (:sine (render sr sr {:frequency 220 :detune cents}))
                want (* 220 (js/Math.pow 2 (/ cents 1200)))]]
    (testing (str cents " cents")
      (is (< (js/Math.abs (dec (/ (h/crossing-frequency sine 0 sr) want))) 1e-4)))))

(deftest means-follow-the-pulse-width
  (doseq [pw [0 0.1 0.25 0.5 0.9 1]
          :let [out (render one-second (whole-seconds one-second) {:frequency 441 :pw pw})]
          wave waves]
    (testing (str wave ", pw " pw)
      (is (< (js/Math.abs (- (h/mean (out wave) settle) (oracle/mean wave pw))) 1e-3)))))

(deftest aliasing-stays-under-the-naive-waveform
  (doseq [f0 [55 110 441 1001 2503]
          pw [0.5 0.2]
          :let [sr one-second
                out (render sr (whole-seconds sr) {:frequency f0 :pw pw})]
          [wave margin] [[:saw 13] [:pulse 13] [:tri 10] [:pwm-saw 13]]]
    (testing (str wave " at " f0 " Hz, pw " pw)
      (is (<= (alias-db (out wave) f0 sr) (- (oracle/naive-alias-db wave f0 pw sr) margin))))))

(deftest fm-below-zero-crossing-makes-bessel-sidebands
  (let [sr one-second
        fc 1000
        fm 200
        n (whole-seconds sr)
        modulator (h/signal {:kind :sine :frequency fm :sample-rate sr} n)]
    (doseq [index [0.1 0.3 0.5]
            :let [sine (:sine (render sr n {:frequency fc :index index} :fm modulator))]
            [f want] (oracle/fm-sidebands fc fm index)
            :when (< f (/ sr 2))]
      (testing (str "index " index " at " f " Hz")
        (is (< (js/Math.abs (- (amplitude sine f sr) want)) 2e-3))))))

(defn- integrated-sine
  "sin(2π Σ f/sr), one sample late, for the frequencies the processor sees."
  [sr ^js fm f0 index]
  (let [out (js/Float32Array. (.-length fm))]
    (loop [i 0 phase 0]
      (when (< i (dec (.-length fm)))
        (let [dt (/ (* f0 (inc (* index (aget fm i)))) sr)
              phase (+ phase (- dt (js/Math.floor (+ phase dt))))]
          (aset out (inc i) (js/Math.sin (* 2 js/Math.PI phase)))
          (recur (inc i) phase))))
    out))

(defspec through-zero-fm-integrates-the-frequency 50
  (prop/for-all [f0 (gen/fmap #(js/Math.fround (js/Math.pow 10 %)) (gen/double* {:min 0 :max 3.5 :NaN? false}))
                 depth (gen/double* {:min 0 :max 1 :NaN? false})
                 seed gen/nat]
    (let [sr 48000
          n 4096
          index (js/Math.fround (* depth (min 10 (dec (/ (* 0.45 sr) f0)))))
          fm (h/signal {:kind :noise :seed (inc seed)} n)
          sine (:sine (render sr n {:frequency f0 :index index} :fm fm))
          want (integrated-sine sr fm f0 index)]
      (< (max-deviation sine want 0 0 n) 1e-4))))

(defspec piecewise-linear-waves-stay-within-full-scale-at-a-constant-frequency 200
  (prop/for-all [f (gen/fmap #(js/Math.fround (js/Math.pow 10 %)) (gen/double* {:min 0 :max 4.3 :NaN? false}))
                 backwards? gen/boolean
                 pw (gen/fmap js/Math.fround (gen/double* {:min 0 :max 1 :NaN? false}))
                 sync-hz (gen/double* {:min 20 :max 20000 :NaN? false})
                 square? gen/boolean]
    (let [sr 48000
          n 2048
          sync (h/signal {:kind (if square? :square :sine) :frequency sync-hz :sample-rate sr} n)
          out (render sr n {:frequency f :pw pw :index (if backwards? 1 0)}
                      :fm (h/signal {:kind :dc :amplitude -2} n)
                      :sync sync)]
      (every? #(<= (h/peak (out %)) 1) [:saw :pulse :tri :pwm-saw]))))

;; Both start from phase zero, where the backward saw steps at once.
(deftest a-negative-frequency-mirrors-the-waveform
  (doseq [f0 [55 441 2503 7919]
          :let [sr one-second
                n 8192
                forward (render sr n {:frequency f0})
                backward (render sr n {:frequency f0 :index 1}
                                 :fm (h/signal {:kind :dc :amplitude -2} n))]
          wave [:saw :tri :sine]]
    (testing (str wave " at " f0 " Hz")
      (is (< (max-deviation (forward wave) (js/Float32Array.from (backward wave) (fn [x _] (- x))) 0 1 n) 1e-4)))))

(deftest hard-sync-locks-to-the-master-period
  (doseq [[period slave] [[480 261.3] [96 1234.5] [37 3001]]
          :let [sr one-second
                n (* 64 period)
                master (h/signal {:kind :sine :frequency (/ sr period) :sample-rate sr} n)
                out (render sr n {:frequency slave :pw 0.3} :sync master)]
          wave waves]
    (testing (str wave ", master period " period ", slave " slave " Hz")
      (is (< (max-deviation (out wave) (out wave) period (* 2 period) (- n period)) 1e-3)))))

(deftest hard-sync-aliases-under-the-naive-synced-waveform
  (doseq [[master slave] [[110 261.3] [441 1234.5] [1001 2711] [2003 5311]]
          :let [sr one-second
                n (whole-seconds sr)
                out (render sr n {:frequency slave}
                            :sync (h/signal {:kind :sine :frequency master :sample-rate sr} n))]
          wave [:saw :tri :sine]]
    (testing (str wave ", master " master ", slave " slave)
      (is (<= (alias-db (out wave) master sr)
              (- (oracle/synced-alias-db wave master slave sr) 12))))))

(defn- render-with-active-outputs [mask frames params]
  (zipmap waves
          (map first
               (h/render (processor 48000) {:frames frames :inputs [nil nil] :params params
                                            :messages [{:activeOutputs mask}]
                                            :output-channels [1 1 1 1 1]}))))

(deftest unlistened-waves-are-skipped-without-changing-the-others
  (let [params {:frequency 440 :pw 0.3}
        full (render 48000 4096 params)
        saw-only (render-with-active-outputs 1 4096 params)]
    (is (= (vec (:saw full)) (vec (:saw saw-only))))
    (is (every? zero? (:sine saw-only)))
    (is (every? zero? (:pulse saw-only)))))
