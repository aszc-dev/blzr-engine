(ns blzr.engine.worklet.mux-contract-node-test
  "What `:mux` claims: in \"fade\" mode input n weighs max(0, 1 − |select − n|);
   in \"step\" mode the input round(select) plays alone and a change ramps over
   1 ms; unplugged inputs are silent; both channels of a stereo input survive."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/mux-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private frames 4096)

(def ^:private levels [0.1 0.2 0.4 0.8])

(defn- dc [level]
  (doto (js/Float32Array. frames) (.fill level)))

(def ^:private all-inputs
  (mapv (fn [level] [(dc level)]) levels))

(defn- render [sr mode params inputs & [opts]]
  (first (h/render (processor sr)
                   (merge {:frames frames :inputs inputs :params params
                           :options {:mode mode} :output-channels [2]}
                          opts))))

(defn- close? [a b]
  (< (js/Math.abs (- a b)) 1e-6))

(defn- weight [select n]
  (max 0 (- 1 (js/Math.abs (- select n)))))

(defspec fade-weights-are-linear-between-neighbours 100
  (prop/for-all [select (gen/double* {:min 0 :max 3 :NaN? false})
                 plugged (gen/vector gen/boolean 4)]
    (let [inputs (mapv (fn [on? chs] (when on? chs)) plugged all-inputs)
          [left right] (render 48000 "fade" {:select select} inputs)
          expected (reduce + (for [n (range 4) :when (plugged n)]
                               (* (weight (js/Math.fround select) n) (levels n))))]
      (and (close? expected (aget left 100))
           (close? expected (aget right 100))))))

(deftest step-plays-the-nearest-input-from-the-start
  (doseq [[select n] [[0 0] [0.49 0] [0.5 1] [1.7 2] [3 3]]]
    (testing (str "select " select)
      (let [[left] (render 48000 "step" {:select select} all-inputs)]
        (is (every? #(close? (levels n) %) (array-seq left)))))))

(deftest step-switches-over-one-millisecond
  (doseq [sr [44100 48000 96000]]
    (testing (str sr " Hz")
      (let [at 1024
            ramp (js/Math.ceil (* 0.001 sr))
            select (doto (js/Float32Array. frames) (.fill 3 at))
            [left] (render sr "step" {:select select} all-inputs)
            step (/ (- (levels 3) (levels 0)) (* 0.001 sr))]
        (is (close? (levels 0) (aget left (dec at))))
        (is (<= (h/max-step left 1 frames) (+ step 1e-6)) "no click")
        (is (close? (levels 3) (aget left (+ at ramp))))
        (is (< (aget left (+ at (quot ramp 2))) (levels 3)))))))

(deftest step-keeps-unit-gain-when-a-switch-is-interrupted
  (let [same (vec (repeat 4 [(dc 0.5)]))
        select (doto (js/Float32Array. frames) (.fill 1 1000) (.fill 2 1020) (.fill 0 1040))
        [left] (render 48000 "step" {:select select} same)]
    (is (every? #(close? 0.5 %) (array-seq left)))))

(deftest select-follows-an-audio-rate-signal
  (let [select (js/Float32Array. frames)
        _ (dotimes [i frames] (aset select i (* 3 (/ i (dec frames)))))
        [left] (render 48000 "fade" {:select select} all-inputs)]
    (is (every? (fn [i]
                  (close? (reduce + (map-indexed #(* (weight (aget select i) %1) %2) levels))
                          (aget left i)))
                (range frames)))))

(deftest a-stereo-input-keeps-its-channels
  (let [[left right] (render 48000 "fade" {:select 0} [[(dc 0.3) (dc -0.3)] nil nil nil])]
    (is (close? 0.3 (aget left 10)))
    (is (close? -0.3 (aget right 10)))))

(deftest the-mode-switches-on-a-message
  (let [[left] (render 48000 "fade" {:select 0.4} all-inputs {:messages [{:mode "step"}]})]
    (is (close? (levels 0) (aget left 100)))))
