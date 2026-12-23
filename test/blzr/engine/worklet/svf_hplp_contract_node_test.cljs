(ns blzr.engine.worklet.svf-hplp-contract-node-test
  "What `:svf-hplp` claims to be: the cascade of an `:svf` highpass output into
   an `:svf` lowpass output, with independent cutoff, detune and resonance per
   stage and one shared drive. It resamples once instead of twice, so it
   runs ahead of the cascade by the second FIR's group delay."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private full-grid? (= "full" (aget js/process.env "DSP_GRID")))

(defn- grid [quick full] (if full-grid? full quick))

(defn- source [file]
  (.readFileSync fs (str "resources/blzr/engine/worklets/" file) "utf8"))

(def ^:private svf-source (source "svf-processor.js"))
(def ^:private hplp-source (source "svf-hplp-processor.js"))

(def ^:private svf (memoize #(:class (h/load-processor svf-source {:sample-rate %}))))
(def ^:private hplp (memoize #(:class (h/load-processor hplp-source {:sample-rate %}))))

(def ^:private claims
  {:cascade-error-db -60
   :max-lead-frames 24})

(defn- stage-params [{:keys [f d r]} drive]
  {:frequency f :detune d :resonance r :drive drive})

(defn- cascade [sr frames input hp lp drive]
  (let [hp-out (h/render (svf sr) {:frames frames :inputs [[input]] :params (stage-params hp drive)
                                   :output-channels [1 1 1 1]})
        lp-out (h/render (svf sr) {:frames frames :inputs [[(get-in hp-out [1 0])]]
                                   :params (stage-params lp drive)
                                   :output-channels [1 1 1 1]})]
    (get-in lp-out [0 0])))

(defn- combined [sr frames input hp lp drive]
  (ffirst (h/render (hplp sr)
                    {:frames frames :inputs [[input]]
                     :params {:hpFrequency (:f hp) :hpDetune (:d hp) :hpResonance (:r hp)
                              :lpFrequency (:f lp) :lpDetune (:d lp) :lpResonance (:r lp)
                              :drive drive}})))

(defn- error-db
  "Level of `a` taken `lead` frames earlier minus `b`, relative to `b`, over
   the settled second half."
  [^js a ^js b lead]
  (let [from (quot (.-length a) 2)
        to (.-length a)
        [err sig] (loop [i from err 0 sig 0]
                    (if (< i to)
                      (let [d (- (aget a (- i lead)) (aget b i))]
                        (recur (inc i) (+ err (* d d)) (+ sig (* (aget b i) (aget b i)))))
                      [err sig]))]
    (* 10 (js/Math.log10 (/ (max err 1e-30) sig)))))

(defn- best-error-db [a b]
  (apply min (for [lead (range 0 (inc (claims :max-lead-frames)))] (error-db a b lead))))

(def ^:private two-tones
  (memoize (fn [sr amplitude frames]
             (let [out (js/Float32Array. frames)]
               (dotimes [i frames]
                 (aset out i (* amplitude (+ (js/Math.sin (/ (* 2 js/Math.PI 440 i) sr))
                                             (* 0.5 (js/Math.sin (/ (* 2 js/Math.PI 3100 i) sr)))))))
               out))))

(deftest matches-the-cascade-of-two-svfs
  (doseq [sr (grid [48000] [44100 48000 96000])
          amplitude [1e-4 0.3 1]
          drive (grid [1 4] [0.5 1 4 20])
          [hp lp] [[{:f 100 :d 0 :r 0.3} {:f 800 :d 0 :r 0.5}]
                   [{:f 400 :d 300 :r 0.7} {:f 3000 :d -200 :r 0.2}]
                   [{:f 55 :d 0 :r 0} {:f 12000 :d 0 :r 0.8}]]
          :let [frames sr
                input (two-tones sr amplitude frames)
                db (best-error-db (combined sr frames input hp lp drive)
                                  (cascade sr frames input hp lp drive))]]
    (testing (str sr " Hz, amplitude " amplitude ", drive " drive ", hp " hp ", lp " lp)
      (is (<= db (claims :cascade-error-db)) (str "error " (.toFixed db 1) " dB")))))

(deftest each-stage-is-controlled-on-its-own
  (let [sr 48000
        frames sr
        input (two-tones sr 0.3 frames)
        base (combined sr frames input {:f 200 :d 0 :r 0.3} {:f 2000 :d 0 :r 0.3} 1)
        peak-after (fn [hp lp] (h/rms (combined sr frames input hp lp 1) (quot frames 2)))
        reference (h/rms base (quot frames 2))]
    (testing "the highpass cutoff leaves the lowpass response where it was"
      (is (< (peak-after {:f 3000 :d 0 :r 0.3} {:f 2000 :d 0 :r 0.3}) reference)))
    (testing "detune moves only its own stage"
      (let [hp-detuned (combined sr frames input {:f 200 :d 2400 :r 0.3} {:f 2000 :d 0 :r 0.3} 1)
            hp-moved (combined sr frames input {:f 800 :d 0 :r 0.3} {:f 2000 :d 0 :r 0.3} 1)
            lp-detuned (combined sr frames input {:f 200 :d 0 :r 0.3} {:f 2000 :d 2400 :r 0.3} 1)
            lp-moved (combined sr frames input {:f 200 :d 0 :r 0.3} {:f 8000 :d 0 :r 0.3} 1)]
        (is (<= (best-error-db hp-detuned hp-moved) -80))
        (is (<= (best-error-db lp-detuned lp-moved) -80))))))
