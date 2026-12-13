(ns blzr.engine.worklet.ladder-contract-node-test
  "What `:ladder` claims to be, checked against oracles written from the
   literature (`ladder-oracle`), not from the processor. Small-signal claims
   use an impulse of 1e-4, where the saturator is linear. DSP_GRID=full
   (`bb test:dsp`) runs every sample rate and cutoff; the default grid is a
   subset."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]
            [blzr.engine.worklet.ladder-oracle :as oracle]))

(def ^:private fs (js/require "fs"))

(def ^:private full-grid? (= "full" (aget js/process.env "DSP_GRID")))

(defn- grid [quick full] (if full-grid? full quick))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/ladder-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private small-signal 1e-4)
(def ^:private small-signal-db (* 20 (js/Math.log10 small-signal)))

(def ^:private output-of-tap
  "Tap n (stages) to output index: the 24 dB output comes first."
  {4 0, 1 1, 2 2, 3 3})

(def ^:private claims
  {;; The transistor mode is the Moog ladder with k = 4 * 1.03 * resonance, so
   ;; it self-oscillates from resonance 1/1.03.
   :transistor-feedback-per-resonance 4.12
   ;; Discretisation lowers the response as the cutoff nears the sample rate;
   ;; the magnitude claim holds below sr/40, peak and pitch above it.
   :moog-magnitude {:tolerance-db 0.6 :max-cutoff-per-sr (/ 1 40)}
   ;; At resonance 0.9; a broader peak moves with the discretisation droop.
   :moog-peak {:tolerance-cents 10}
   :oscillation {:silent-below 0.96 :sounds-from 0.98 :tolerance-cents 15}
   :tb303-shape {:tolerance-db 0.15}
   :tap-dc {:tolerance-db 0.05}
   :tap-slope {:tolerance-db-per-octave 0.7}})

(defn- cents [ratio] (* 1200 (js/Math.log2 ratio)))

(defn- render [{:keys [sample-rate mode params frames input]}]
  (mapv first (h/render (processor sample-rate)
                        {:frames frames
                         :inputs [[input]]
                         :params params
                         :options {:mode mode}
                         :output-channels [1 1 1 1]})))

(defn- impulse-responses [sample-rate mode params]
  (let [frames (if (< (:frequency params) 200) 131072 32768)]
    (render {:sample-rate sample-rate :mode mode :params params :frames frames
             :input (h/signal {:kind :impulse :amplitude small-signal} frames)})))

(defn- gain-db [ir frequency sample-rate]
  (- (h/magnitude-db ir frequency sample-rate) small-signal-db))

(defn- measured-peak-ratio [ir cutoff sample-rate]
  (oracle/peak-ratio #(if (< (* % cutoff) (* 0.45 sample-rate))
                        (gain-db ir (* % cutoff) sample-rate)
                        ##-Inf)))

(def ^:private ratios [0.1 0.25 0.5 1 2 4])

(deftest transistor-is-the-moog-ladder
  (let [{:keys [tolerance-db max-cutoff-per-sr]} (claims :moog-magnitude)
        k-per-r (claims :transistor-feedback-per-resonance)]
    (doseq [sr (grid [48000] [44100 48000 96000])
            cutoff (grid [100 1000] [50 100 300 1000 2000])
            :when (<= cutoff (* max-cutoff-per-sr sr))
            r [0 0.5 0.9]
            :let [irs (impulse-responses sr "transistor" {:frequency cutoff :resonance r})]
            tap [1 2 3 4]
            x ratios
            :when (< (* x cutoff) (/ sr 4))]
      (is (<= (js/Math.abs (- (gain-db (irs (output-of-tap tap)) (* x cutoff) sr)
                              (oracle/moog-db {:k (* k-per-r r) :n tap} x)))
              tolerance-db)
          (str "sr " sr ", cutoff " cutoff ", resonance " r ", tap " tap ", at " x " fc")))))

(deftest transistor-resonance-peaks-where-the-moog-ladder-does
  (let [k-per-r (claims :transistor-feedback-per-resonance)]
    (doseq [sr (grid [48000] [44100 96000])
            cutoff (grid [1000 8000] [100 1000 5000 10000])
            :let [r 0.9
                  ir (first (impulse-responses sr "transistor" {:frequency cutoff :resonance r}))
                  expected (oracle/peak-ratio #(oracle/moog-db {:k (* k-per-r r) :n 4} %))]]
      (is (<= (js/Math.abs (cents (/ (measured-peak-ratio ir cutoff sr) expected)))
              (get-in claims [:moog-peak :tolerance-cents]))
          (str "sr " sr ", cutoff " cutoff ", resonance " r)))))

(deftest transistor-self-oscillates-at-the-cutoff
  (let [{:keys [silent-below sounds-from tolerance-cents]} (claims :oscillation)]
    (is (< silent-below (/ 4 (claims :transistor-feedback-per-resonance)) sounds-from)
        "the Moog threshold k = 4 lies between the two resonances")
    (doseq [sr (grid [48000] [44100 96000])
            cutoff (grid [200 5000] [50 200 1000 5000 10000])
            r [silent-below sounds-from 1]
            :let [frames (* 2 sr)
                  out (first (render {:sample-rate sr :mode "transistor" :frames frames
                                      :params {:frequency cutoff :resonance r}
                                      :input (h/signal {:kind :impulse :amplitude 1e-3} frames)}))
                  tail (* 3 (quot frames 4))]]
      (testing (str "sr " sr ", cutoff " cutoff ", resonance " r)
        (if (< r sounds-from)
          (is (< (h/peak out tail) 1e-6))
          (let [f (h/crossing-frequency out tail sr)]
            (is (>= (h/rms out tail) (* 0.99 (h/rms (.subarray out 0 tail) (quot frames 4))))
                "the oscillation does not decay")
            (is (and f (<= (js/Math.abs (cents (/ f cutoff))) tolerance-cents)))))))))

(deftest diode-has-the-tb303-shape
  (testing "at resonance 0 the response is Stinchcombe's TB-303 model, up to a cutoff scale"
    (doseq [sr (grid [48000] [44100 48000 96000])
            cutoff (grid [1000] [200 1000 5000])
            :let [ir (first (impulse-responses sr "diode" {:frequency cutoff :resonance 0}))
                  xs (filter #(< (* % cutoff) (/ sr 4)) ratios)
                  measured (mapv #(gain-db ir (* % cutoff) sr) xs)
                  error (fn [scale]
                          (apply max (map #(js/Math.abs (- %2 (oracle/tb303-db {:k 0} (* scale %1))))
                                          xs measured)))
                  best (apply min (map #(error (* 0.005 %)) (range 160 360)))]]
      (is (<= best (get-in claims [:tb303-shape :tolerance-db]))
          (str "sr " sr ", cutoff " cutoff)))))

(deftest taps-pass-dc-at-unity-and-fall-6-db-per-octave-per-stage
  (doseq [sr (grid [48000] [44100 96000])
          mode ["diode" "transistor"]
          :let [cutoff (/ sr 320)
                irs (impulse-responses sr mode {:frequency cutoff :resonance 0})]
          tap [1 2 3 4]
          :let [ir (irs (output-of-tap tap))
                slope (- (gain-db ir (* 16 cutoff) sr) (gain-db ir (* 8 cutoff) sr))]]
    (testing (str mode ", sr " sr ", tap " tap)
      (is (<= (js/Math.abs (gain-db ir 0 sr)) (get-in claims [:tap-dc :tolerance-db])))
      (is (<= (js/Math.abs (+ slope (* 6 tap)))
              (get-in claims [:tap-slope :tolerance-db-per-octave]))
          (str slope " dB/oct")))))

(defn- max-difference [a b]
  (reduce max 0 (map #(js/Math.abs (- %1 %2)) (array-seq a) (array-seq b))))

(defn- noise-render [mode params input]
  (render {:sample-rate 48000 :mode mode :params params :frames (.-length input) :input input}))

(deftest detune-is-a-frequency-ratio
  (let [input (h/signal {:kind :noise :amplitude 0.5} 8192)]
    (doseq [mode ["diode" "transistor"]
            detune [-1900 700 2400]
            :let [by-detune (noise-render mode {:frequency 440 :detune detune :resonance 0.8} input)
                  by-frequency (noise-render mode {:frequency (* 440 (js/Math.pow 2 (/ detune 1200)))
                                                   :resonance 0.8} input)]]
      (is (every? true? (map #(<= (max-difference %1 %2) (* 1e-5 (h/peak %1))) by-detune by-frequency))
          (str mode ", detune " detune)))))

(deftest drive-is-input-level
  (testing "drive d on input x equals drive 1 on input d·x, scaled back by d"
    (doseq [mode ["diode" "transistor"]
            drive [0.5 4 20]
            :let [input (h/signal {:kind :noise :amplitude 0.5} 8192)
                  driven (noise-render mode {:frequency 800 :resonance 0.8 :drive drive} input)
                  louder (noise-render mode {:frequency 800 :resonance 0.8 :drive 1}
                                       (.map input #(* drive %)))]]
      (is (every? true? (map #(<= (max-difference (.map %1 (fn [y] (* drive y))) %2) (* 1e-6 (h/peak %2)))
                             driven louder))
          (str mode ", drive " drive)))))

(deftest louder-input-compresses-the-peak
  (doseq [mode ["diode" "transistor"]
          :let [sr 48000
                frames (quot sr 2)
                gain (fn [level]
                       (let [input (h/signal {:kind :sine :amplitude level :frequency 1000 :sample-rate sr} frames)
                             out (first (render {:sample-rate sr :mode mode :frames frames :input input
                                                 :params {:frequency 1000 :resonance 0.9}}))]
                         (/ (h/rms out (quot frames 2)) (h/rms input (quot frames 2)))))
                gains (mapv #(gain (js/Math.pow 10 (/ % 20))) [-80 -40 -20 -12 -6 0])]]
    (is (every? (fn [[quieter louder]] (<= louder (* quieter (+ 1 1e-4)))) (partition 2 1 gains))
        (str mode ": " gains))))
