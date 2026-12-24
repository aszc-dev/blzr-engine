(ns blzr.engine.worklet.fm-op-contract-node-test
  "What `:fm-op` claims: the carrier frequency times ratio and detune, the
   Bessel sidebands of `fm-op-oracle`, and self-feedback that adds harmonics
   without oscillating at Nyquist."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]
            [blzr.engine.worklet.fm-op-oracle :as oracle]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/fm-op-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private rates [44100 48000 96000])

(defn- render
  "One second of output."
  [sr params & [pm]]
  (-> (h/render (processor sr) {:frames sr :inputs [(when pm [pm])] :params params})
      ffirst
      (.subarray 0 sr)))

(defn- settled
  "The second second of output, past the first cycle, which starts at zero
   instead of on the feedback branch."
  [sr params]
  (-> (h/render (processor sr) {:frames (* 2 sr) :inputs [nil] :params params})
      ffirst
      (.subarray sr (* 2 sr))))

(defn- amplitude [^js a f sr]
  (/ (* 2 (js/Math.pow 10 (/ (h/magnitude-db a f sr) 20))) (.-length a)))

(deftest the-carrier-runs-at-frequency-times-ratio-and-detune
  (doseq [sr rates
          [frequency ratio detune] [[220 1 0] [220 3.5 0] [110 0.25 700] [1000 2 -1200] [55 16 37]]]
    (testing (str sr " Hz, " frequency " x " ratio ", " detune " ct")
      (let [out (render sr {:frequency frequency :ratio ratio :detune detune})
            f (* frequency ratio (js/Math.pow 2 (/ detune 1200)))
            worst (reduce (fn [m i] (max m (js/Math.abs (- (aget out i) (js/Math.sin (/ (* 2 js/Math.PI f i) sr))))))
                          0 (range sr))]
        (is (< worst 1e-3))))))

(deftest phase-modulation-makes-bessel-sidebands
  (doseq [sr rates
          [fc fm] [[2000 300] [500 700]]
          index [0.5 2 5 10]
          :let [modulator (h/signal {:kind :sine :frequency fm :sample-rate sr} sr)
                out (render sr {:frequency fc :index index} modulator)]
          [f want] (oracle/pm-sidebands fc fm index)
          :when (< f (/ sr 2))]
    (testing (str sr " Hz, " fc "/" fm ", index " index " at " f " Hz")
      (is (< (js/Math.abs (- (amplitude out f sr) want)) 1e-3)))))

(deftest negative-modulation-runs-the-phase-backwards
  (let [sr 48000
        ramp (js/Float32Array. sr)
        _ (dotimes [i sr] (aset ramp i (- (/ i sr))))
        out (render sr {:frequency 0 :index 16} ramp)]
    (is (< (js/Math.abs (- (aget out 1000) (js/Math.sin (* -16 (/ 1000 sr))))) 1e-5))))

(defn- inharmonic-db
  "Power of `a` outside the harmonics of `f0` and DC, against its total."
  [^js a f0 sr]
  (let [total (js/Math.pow (h/rms a) 2)
        dc (js/Math.pow (h/mean a) 2)
        harmonics (reduce + (for [k (range 1 (js/Math.ceil (/ sr 2 f0)))]
                              (/ (js/Math.pow (amplitude a (* k f0) sr) 2) 2)))]
    (* 10 (js/Math.log10 (/ (max 1e-30 (- total dc harmonics)) total)))))

(deftest feedback-stays-bounded-and-periodic
  (doseq [sr rates
          [f0 limit] [[55 -60] [220 -55] [880 -40]]
          feedback [0.25 0.5 0.75 1]]
    (testing (str sr " Hz, " f0 " Hz, feedback " feedback)
      (let [out (settled sr {:frequency f0 :feedback feedback})]
        (is (<= (h/peak out) 1))
        (is (< (inharmonic-db out f0 sr) limit))))))

(deftest full-feedback-is-saw-like
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [out (settled sr {:frequency 220 :feedback 1})
            harmonic #(/ (amplitude out (* % 220) sr) (amplitude out 220 sr))]
        (is (< 0.35 (harmonic 2) 0.65))
        (is (< 0.2 (harmonic 3) 0.45))
        (is (< 0.08 (harmonic 6) 0.25))))))
