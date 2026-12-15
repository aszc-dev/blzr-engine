(ns blzr.engine.worklet.svf-contract-node-test
  "What `:svf` claims to be, checked against `svf-oracle` (continuous-time
   2-pole SVF). Small-signal claims use an impulse of 1e-4."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]
            [blzr.engine.worklet.ladder-oracle :as ladder-oracle]
            [blzr.engine.worklet.svf-oracle :as oracle]))

(def ^:private fs (js/require "fs"))

(def ^:private full-grid? (= "full" (aget js/process.env "DSP_GRID")))

(defn- grid [quick full] (if full-grid? full quick))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/svf-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private small-signal 1e-4)
(def ^:private small-signal-db (* 20 (js/Math.log10 small-signal)))

(def ^:private output-index {:lp 0 :hp 1 :bp 2 :notch 3})

(def ^:private claims
  {:taper {:db-per-resonance 40 :end 0.97 :self-osc-damp -0.04}
   :magnitude {:tolerance-db 0.6 :max-cutoff-per-sr (/ 1 40)}
   :peak {:tolerance-cents 10}
   :even-peak {:db-per-resonance 40 :tolerance-db 1.5}
   :oscillation {:silent-below 0.96 :sounds-from 0.98 :tolerance-cents 15}
   :notch-depth-db -50
   :slope {:tolerance-db-per-octave 0.7}})

(defn- svf-two-r [r]
  (let [{:keys [db-per-resonance end self-osc-damp]} (claims :taper)
        below #(* js/Math.SQRT2 (js/Math.pow 10 (/ (* (- db-per-resonance) %) 20)))]
    (if (<= r end)
      (below r)
      (+ (below end) (* (- self-osc-damp (below end)) (/ (- r end) (- 1 end)))))))

(defn- cents [ratio] (* 1200 (js/Math.log2 ratio)))

(defn- render [{:keys [sample-rate params frames input]}]
  (mapv first (h/render (processor sample-rate)
                        {:frames frames
                         :inputs [[input]]
                         :params params
                         :output-channels [1 1 1 1]})))

(defn- impulse-responses [sample-rate params]
  (let [frames (if (or (< (:frequency params) 200) (pos? (or (:resonance params) 0)))
                 (* 2 sample-rate)
                 32768)]
    (render {:sample-rate sample-rate :params params :frames frames
             :input (h/signal {:kind :impulse :amplitude small-signal} frames)})))

(defn- gain-db [ir frequency sample-rate]
  (- (h/magnitude-db ir frequency sample-rate) small-signal-db))

(defn- measured-peak-ratio [ir cutoff sample-rate]
  (ladder-oracle/peak-ratio #(if (< (* % cutoff) (* 0.45 sample-rate))
                               (gain-db ir (* % cutoff) sample-rate)
                               ##-Inf)))

(def ^:private ratios [0.1 0.25 0.5 1 2 4])

(deftest outputs-match-analog-svf
  (let [{:keys [tolerance-db max-cutoff-per-sr]} (claims :magnitude)]
    (doseq [sr (grid [48000] [44100 48000 96000])
            cutoff (grid [200 1000] [100 200 1000 2000])
            :when (<= cutoff (* max-cutoff-per-sr sr))
            r [0 0.3 0.6]
            :let [irs (impulse-responses sr {:frequency cutoff :resonance r})
                  two-r (svf-two-r r)]
            output [:lp :hp :bp :notch]
            x ratios
            :when (and (< (* x cutoff) (/ sr 4))
                       (not (and (= output :notch) (= x 1))))]
      (is (<= (js/Math.abs (- (gain-db (irs (output-index output)) (* x cutoff) sr)
                              (oracle/svf-db {:two-r two-r :output output} x)))
              tolerance-db)
          (str "sr " sr ", cutoff " cutoff ", r " r ", " (name output) " at " x " fc")))))

(deftest notch-cancels-the-cutoff
  (doseq [sr (grid [48000] [44100 96000])
          cutoff (grid [1000] [200 1000 4000])
          r [0 0.5]
          :let [ir ((impulse-responses sr {:frequency cutoff :resonance r}) (output-index :notch))]]
    (is (<= (gain-db ir cutoff sr) (claims :notch-depth-db))
        (str "sr " sr ", cutoff " cutoff ", r " r))))

(deftest lp-and-hp-fall-12-db-per-octave
  (doseq [sr (grid [48000] [44100 96000])
          :let [cutoff (/ sr 128)
                irs (impulse-responses sr {:frequency cutoff :resonance 0})
                lp-slope (- (gain-db (irs 0) (* 16 cutoff) sr) (gain-db (irs 0) (* 8 cutoff) sr))
                hp-slope (- (gain-db (irs 1) (/ cutoff 8) sr) (gain-db (irs 1) (/ cutoff 16) sr))]]
    (is (<= (js/Math.abs (+ lp-slope 12)) (get-in claims [:slope :tolerance-db-per-octave])))
    (is (<= (js/Math.abs (- hp-slope 12)) (get-in claims [:slope :tolerance-db-per-octave])))))

(deftest self-oscillates-at-the-cutoff
  (let [{:keys [silent-below sounds-from tolerance-cents]} (claims :oscillation)]
    (is (> (svf-two-r silent-below) 0 (svf-two-r sounds-from)))
    (doseq [sr (grid [48000] [44100 96000])
            cutoff (grid [200 5000] [50 200 1000 5000 10000])
            r [silent-below sounds-from 1]
            :let [frames (* 2 sr)
                  out (first (render {:sample-rate sr :frames frames
                                      :params {:frequency cutoff :resonance r}
                                      :input (h/signal {:kind :impulse :amplitude 1e-3} frames)}))
                  tail (* 3 (quot frames 4))]]
      (testing (str "sr " sr ", cutoff " cutoff ", resonance " r)
        (if (< r sounds-from)
          (is (< (h/peak out tail) 1e-6))
          (let [f (h/crossing-frequency out tail sr)]
            (is (>= (h/rms out tail) (* 0.99 (h/rms (.subarray out 0 tail) (quot frames 4)))))
            (is (and f (<= (js/Math.abs (cents (/ f cutoff))) tolerance-cents)))))))))

(deftest resonance-raises-the-peak-evenly
  (let [{:keys [db-per-resonance tolerance-db]} (claims :even-peak)
        peak-over-dc (fn [sr cutoff r]
                       (let [ir (first (impulse-responses sr {:frequency cutoff :resonance r}))]
                         (- (gain-db ir (* cutoff (measured-peak-ratio ir cutoff sr)) sr)
                            (gain-db ir (/ cutoff 8) sr))))]
    (doseq [sr (grid [48000] [44100 96000])
            cutoff (grid [1000] [300 1000 3000])
            [r0 r1] [[0.25 0.5] [0.5 0.75]]]
      (is (<= (js/Math.abs (- (- (peak-over-dc sr cutoff r1) (peak-over-dc sr cutoff r0))
                              (* db-per-resonance (- r1 r0))))
              tolerance-db)
          (str "sr " sr ", cutoff " cutoff ", r " r0 " to " r1)))))

(defn- max-difference [a b]
  (reduce max 0 (map #(js/Math.abs (- %1 %2)) (array-seq a) (array-seq b))))

(deftest detune-is-a-frequency-ratio
  (let [input (h/signal {:kind :noise :amplitude 0.5} 8192)]
    (doseq [detune [-1900 700 2400]
            :let [by-detune (render {:sample-rate 48000 :frames 8192 :input input
                                     :params {:frequency 440 :detune detune :resonance 0.6}})
                  by-frequency (render {:sample-rate 48000 :frames 8192 :input input
                                        :params {:frequency (* 440 (js/Math.pow 2 (/ detune 1200)))
                                                 :resonance 0.6}})]]
      (is (every? true? (map #(<= (max-difference %1 %2) (* 1e-5 (h/peak %1))) by-detune by-frequency))
          (str "detune " detune)))))

(deftest drive-is-input-level
  (let [input (h/signal {:kind :noise :amplitude 0.5} 8192)]
    (doseq [drive [0.5 4 20]
            :let [driven (render {:sample-rate 48000 :frames 8192 :input input
                                  :params {:frequency 800 :resonance 0.7 :drive drive}})
                  louder (render {:sample-rate 48000 :frames 8192 :input (.map input #(* drive %))
                                  :params {:frequency 800 :resonance 0.7 :drive 1}})]]
      (is (every? true? (map #(<= (max-difference (.map %1 (fn [y] (* drive y))) %2) (* 1e-6 (h/peak %2)))
                             driven louder))
          (str "drive " drive)))))

(deftest louder-input-compresses-the-peak
  (let [sr 48000
        frames (quot sr 2)
        gain (fn [level]
               (let [input (h/signal {:kind :sine :amplitude level :frequency 1000 :sample-rate sr} frames)
                     out (first (render {:sample-rate sr :frames frames :input input
                                         :params {:frequency 1000 :resonance 0.8}}))]
                 (/ (h/rms out (quot frames 2)) (h/rms input (quot frames 2)))))
        gains (mapv #(gain (js/Math.pow 10 (/ % 20))) [-80 -40 -20 -12 -6 0])]
    (is (every? (fn [[quieter louder]] (<= louder (* quieter (+ 1 1e-4)))) (partition 2 1 gains))
        (str gains))))
