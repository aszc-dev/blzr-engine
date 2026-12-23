(ns blzr.engine.worklet.noise-contract-node-test
  "What `:noise` claims to be: each colour's level, and its spectrum against
   the ideal shape (white flat, pink 1/f, brown a one-pole lowpass at 150 Hz),
   over 20 Hz–10 kHz at every sample rate. The renders take their seed from
   `processorOptions.seed`, so these statistics are reproducible; the tolerances cover the estimate's spread
   over seeds. DSP_GRID=full runs every sample rate and three seeds."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private full-grid? (= "full" (aget js/process.env "DSP_GRID")))

(defn- grid [quick full] (if full-grid? full quick))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/noise-processor.js" "utf8"))

(def ^:private claims
  {:rms {"white" (/ 1 (js/Math.sqrt 3)) "pink" 0.2 "brown" 0.2}
   :rms-tolerance 0.03
   :shape {"white" (constantly 1)
           "pink" #(/ 1 %)
           "brown" #(/ 1 (+ 1 (* (/ % 150) (/ % 150))))}
   :shape-tolerance-db 0.6
   :octaves (mapv #(* 20 (js/Math.pow 2 %)) (range 9))})

(def ^:private seconds 8)
(def ^:private fft-size 65536)

(defn- render [type sample-rate seed]
  (let [proc (:class (h/load-processor source {:sample-rate sample-rate}))]
    (ffirst (h/render proc {:frames (* seconds sample-rate) :inputs []
                            :options {:type type :seed seed}}))))

(defn- shape-band-db
  "The ideal shape's mean over the same bins `band-power-db` averages."
  [shape size sample-rate lo hi]
  (let [bins (range (js/Math.ceil (/ (* lo size) sample-rate))
                    (inc (js/Math.floor (/ (* hi size) sample-rate))))]
    (* 10 (js/Math.log10 (/ (reduce + (map #(shape (/ (* % sample-rate) size)) bins))
                            (count bins))))))

(deftest each-colour-has-its-level-and-shape
  (doseq [sr (grid [48000] [44100 48000 96000])
          seed (grid [1] [1 2 3])
          type ["white" "pink" "brown"]
          :let [out (render type sr seed)
                spectrum (h/power-spectrum out fft-size)
                shape (get-in claims [:shape type])
                deviations (mapv (fn [lo]
                                   (- (h/band-power-db spectrum fft-size sr lo (* 2 lo))
                                      (shape-band-db shape fft-size sr lo (* 2 lo))))
                                 (claims :octaves))
                mean (/ (reduce + deviations) (count deviations))]]
    (testing (str type ", sr " sr ", seed " seed)
      (is (<= (js/Math.abs (- (h/rms out) (get-in claims [:rms type])))
              (* (claims :rms-tolerance) (get-in claims [:rms type])))
          (str "rms " (h/rms out)))
      (is (every? #(<= (js/Math.abs (- % mean)) (claims :shape-tolerance-db)) deviations)
          (str "octave deviations from the ideal shape, dB: " (mapv #(.toFixed (- % mean) 2) deviations))))))

(defn- render-channels [type seed channels]
  (let [proc (:class (h/load-processor source {:sample-rate 48000}))]
    (first (h/render proc {:frames 4096 :inputs [] :output-channels [channels]
                           :options (cond-> {:type type} seed (assoc :seed seed))}))))

(deftest a-seed-reproduces-the-stream
  (doseq [type ["white" "pink" "brown"]]
    (testing type
      (is (= (vec (first (render-channels type 7 1))) (vec (first (render-channels type 7 1)))))
      (is (not= (vec (first (render-channels type 7 1))) (vec (first (render-channels type 8 1))))))))

(deftest output-channels-draw-their-own-noise
  (doseq [type ["white" "pink" "brown"]
          :let [[left right] (render-channels type 3 2)]]
    (testing type
      (is (not= (vec left) (vec right)))
      (is (<= (js/Math.abs (- (h/rms left 2048) (h/rms right 2048)))
              (* 0.2 (h/rms left 2048)))))))
