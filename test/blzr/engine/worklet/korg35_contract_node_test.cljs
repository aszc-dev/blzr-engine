(ns blzr.engine.worklet.korg35-contract-node-test
  "What `:korg35` claims to be, checked against `korg35-oracle` (Stinchcombe /
   Pirkle Sallen-Key LPF and HPF). Small-signal claims use an impulse of 1e-4."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]
            [blzr.engine.worklet.korg35-oracle :as oracle]
            [blzr.engine.worklet.ladder-oracle :as ladder-oracle]))

(def ^:private fs (js/require "fs"))

(def ^:private full-grid? (= "full" (aget js/process.env "DSP_GRID")))

(defn- grid [quick full] (if full-grid? full quick))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/korg35-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private small-signal 1e-4)
(def ^:private small-signal-db (* 20 (js/Math.log10 small-signal)))

(def ^:private claims
  {:taper {:db-per-resonance 40 :end 0.97 :self-osc-k 2.06}
   :magnitude {:tolerance-db 0.6 :max-cutoff-per-sr (/ 1 40)}
   :even-peak {:db-per-resonance 40 :tolerance-db 1.5}
   :oscillation {:silent-below 0.96 :sounds-from 0.98 :tolerance-cents 15}
   :passband-preserved-db 0.2
   :slope {:tolerance-db-per-octave 0.7}})

(defn- korg35-k [r]
  (let [{:keys [db-per-resonance end self-osc-k]} (claims :taper)
        below #(* 2 (- 1 (js/Math.pow 10 (/ (* (- db-per-resonance) %) 20))))]
    (if (<= r end)
      (below r)
      (+ (below end) (* (- self-osc-k (below end)) (/ (- r end) (- 1 end)))))))

(defn- cents [ratio] (* 1200 (js/Math.log2 ratio)))

(defn- render [{:keys [sample-rate mode params frames input]}]
  (ffirst (h/render (processor sample-rate)
                    {:frames frames
                     :inputs [[input]]
                     :params params
                     :options {:mode mode}
                     :output-channels [1]})))

(defn- impulse-response [sample-rate mode params]
  (let [frames (if (or (< (:frequency params) 200) (pos? (or (:resonance params) 0)))
                 (* 2 sample-rate)
                 32768)]
    (render {:sample-rate sample-rate :mode mode :params params :frames frames
             :input (h/signal {:kind :impulse :amplitude small-signal} frames)})))

(defn- gain-db [ir frequency sample-rate]
  (- (h/magnitude-db ir frequency sample-rate) small-signal-db))

(defn- measured-peak-ratio [ir cutoff sample-rate]
  (ladder-oracle/peak-ratio #(if (< (* % cutoff) (* 0.45 sample-rate))
                               (gain-db ir (* % cutoff) sample-rate)
                               ##-Inf)))

(def ^:private ratios [0.1 0.25 0.5 1 2 4])

(deftest matches-sallen-key-oracle
  (let [{:keys [tolerance-db max-cutoff-per-sr]} (claims :magnitude)]
    (doseq [mode ["lowpass" "highpass"]
            sr (grid [48000] [44100 48000 96000])
            cutoff (grid [200 1000] [100 200 1000 2000])
            :when (<= cutoff (* max-cutoff-per-sr sr))
            r [0 0.3 0.6]
            :let [ir (impulse-response sr mode {:frequency cutoff :resonance r})
                  k (korg35-k r)]
            x ratios
            :when (< (* x cutoff) (/ sr 4))]
      (is (<= (js/Math.abs (- (gain-db ir (* x cutoff) sr)
                              (oracle/korg35-db {:k k :mode mode} x)))
              tolerance-db)
          (str mode ", sr " sr ", cutoff " cutoff ", r " r " at " x " fc")))))

(deftest passband-does-not-drop-with-resonance
  (doseq [sr (grid [48000] [44100 96000])
          r [0 0.5 0.9]
          :let [lp-ir (impulse-response sr "lowpass" {:frequency 1000 :resonance r})
                hp-ir (impulse-response sr "highpass" {:frequency 200 :resonance r})]]
    (is (<= (js/Math.abs (gain-db lp-ir 0 sr)) (claims :passband-preserved-db))
        (str "lowpass DC at r " r))
    (is (<= (js/Math.abs (gain-db hp-ir 4000 sr)) (claims :passband-preserved-db))
        (str "highpass passband at r " r))))

(deftest slopes-are-12-db-per-octave
  (doseq [sr (grid [48000] [44100 96000])
          :let [cutoff (/ sr 128)
                lp-ir (impulse-response sr "lowpass" {:frequency cutoff :resonance 0})
                hp-ir (impulse-response sr "highpass" {:frequency cutoff :resonance 0})
                lp-slope (- (gain-db lp-ir (* 16 cutoff) sr) (gain-db lp-ir (* 8 cutoff) sr))
                hp-slope (- (gain-db hp-ir (/ cutoff 8) sr) (gain-db hp-ir (/ cutoff 16) sr))]]
    (is (<= (js/Math.abs (+ lp-slope 12)) (get-in claims [:slope :tolerance-db-per-octave])))
    (is (<= (js/Math.abs (- hp-slope 12)) (get-in claims [:slope :tolerance-db-per-octave])))))

(deftest self-oscillates-at-the-cutoff
  (let [{:keys [silent-below sounds-from tolerance-cents]} (claims :oscillation)]
    (is (< (korg35-k silent-below) 2 (korg35-k sounds-from)))
    (doseq [mode ["lowpass" "highpass"]
            sr (grid [48000] [44100 96000])
            cutoff (grid [200 5000] [50 200 1000 5000 10000])
            r [silent-below sounds-from 1]
            :let [frames (* 2 sr)
                  out (render {:sample-rate sr :mode mode :frames frames
                               :params {:frequency cutoff :resonance r}
                               :input (h/signal {:kind :impulse :amplitude 1e-3} frames)})
                  tail (* 3 (quot frames 4))]]
      (testing (str mode ", sr " sr ", cutoff " cutoff ", resonance " r)
        (if (< r sounds-from)
          (is (< (h/peak out tail) 1e-6))
          (let [f (h/crossing-frequency out tail sr)]
            (is (>= (h/rms out tail) (* 0.99 (h/rms (.subarray out 0 tail) (quot frames 4)))))
            (is (and f (<= (js/Math.abs (cents (/ f cutoff))) tolerance-cents)))))))))

(deftest resonance-raises-the-peak-evenly
  (let [{:keys [db-per-resonance tolerance-db]} (claims :even-peak)
        peak-over-passband
        (fn [mode sr cutoff r]
          (let [ir (impulse-response sr mode {:frequency cutoff :resonance r})
                ref-f (if (= mode "lowpass") (/ cutoff 8) (* cutoff 8))]
            (- (gain-db ir (* cutoff (measured-peak-ratio ir cutoff sr)) sr)
               (gain-db ir ref-f sr))))]
    (doseq [mode ["lowpass" "highpass"]
            sr (grid [48000] [44100 96000])
            cutoff (grid [1000] [300 1000 2000])
            [r0 r1] [[0.25 0.5] [0.5 0.75]]]
      (is (<= (js/Math.abs (- (- (peak-over-passband mode sr cutoff r1) (peak-over-passband mode sr cutoff r0))
                              (* db-per-resonance (- r1 r0))))
              tolerance-db)
          (str mode ", sr " sr ", cutoff " cutoff ", r " r0 " to " r1)))))

(defn- max-difference [a b]
  (reduce max 0 (map #(js/Math.abs (- %1 %2)) (array-seq a) (array-seq b))))

(deftest detune-is-a-frequency-ratio
  (let [input (h/signal {:kind :noise :amplitude 0.5} 8192)]
    (doseq [mode ["lowpass" "highpass"]
            detune [-1900 700 2400]
            :let [by-detune (render {:sample-rate 48000 :mode mode :frames 8192 :input input
                                     :params {:frequency 440 :detune detune :resonance 0.6}})
                  by-frequency (render {:sample-rate 48000 :mode mode :frames 8192 :input input
                                        :params {:frequency (* 440 (js/Math.pow 2 (/ detune 1200)))
                                                 :resonance 0.6}})]]
      (is (<= (max-difference by-detune by-frequency) (* 1e-5 (h/peak by-detune)))
          (str mode ", detune " detune)))))

(deftest drive-is-input-level
  (let [input (h/signal {:kind :noise :amplitude 0.5} 8192)]
    (doseq [mode ["lowpass" "highpass"]
            drive [0.5 4 20]
            :let [driven (render {:sample-rate 48000 :mode mode :frames 8192 :input input
                                  :params {:frequency 800 :resonance 0.7 :drive drive}})
                  louder (render {:sample-rate 48000 :mode mode :frames 8192 :input (.map input #(* drive %))
                                  :params {:frequency 800 :resonance 0.7 :drive 1}})]]
      (is (<= (max-difference (.map driven #(* drive %)) louder) (* 1e-6 (h/peak louder)))
          (str mode ", drive " drive)))))

(deftest louder-input-compresses-the-peak
  (doseq [mode ["lowpass" "highpass"]
          :let [sr 48000
                frames (quot sr 2)
                gain (fn [level]
                       (let [input (h/signal {:kind :sine :amplitude level :frequency 1000 :sample-rate sr} frames)
                             out (render {:sample-rate sr :mode mode :frames frames :input input
                                          :params {:frequency 1000 :resonance 0.8}})]
                         (/ (h/rms out (quot frames 2)) (h/rms input (quot frames 2)))))
                gains (mapv #(gain (js/Math.pow 10 (/ % 20))) [-80 -40 -20 -12 -6 0])]]
    (is (every? (fn [[quieter louder]] (<= louder (* quieter (+ 1 1e-4)))) (partition 2 1 gains))
        (str mode ": " gains))))
