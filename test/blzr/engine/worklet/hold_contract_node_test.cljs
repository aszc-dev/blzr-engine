(ns blzr.engine.worklet.hold-contract-node-test
  "What `:hold` claims, checked on trigger trains whose edges are known by
   construction: each pulse starts at or above 0.5, may chatter down to 0.25
   while high, and each gap stays below 0.25. Both thresholds are hit exactly. Sample mode then holds the input
   from the first frame of each pulse; track mode follows the input inside
   pulses and holds the last value of each. Values are copied, not computed,
   so the comparison is exact."
  (:require [cljs.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private processor
  (:class (h/load-processor
           (.readFileSync fs "resources/blzr/engine/worklets/sample-hold-processor.js" "utf8")
           {:sample-rate 48000})))

(def ^:private gen-train
  "Alternating [gap pulse …] segment lengths, the first gap possibly empty."
  (gen/let [first-gap (gen/choose 0 300)
            rest (gen/vector (gen/choose 1 300) 2 40)]
    (into [first-gap] rest)))

(defn- pulses
  "[start end) of each pulse in `train`."
  [train]
  (->> (reductions + 0 train)
       (partition 2 1)
       (map vec)
       (drop 1)
       (take-nth 2)))

(defn- trigger [train seed]
  (let [n (reduce + train)
        jitter (h/signal {:kind :noise :seed seed} n)
        out (js/Float32Array. n)
        high? (set (mapcat #(apply range %) (pulses train)))
        starts (set (map first (pulses train)))
        seconds (set (map (comp inc first) (pulses train)))]
    (dotimes [i n]
      (let [u (* 0.5 (inc (aget jitter i)))
            edge? (< u 0.3)]
        (aset out i (cond (starts i) (if edge? 0.5 (+ 0.5 (* 0.7 u)))
                          (and (high? i) (seconds i) edge?) 0.25
                          (high? i) (+ 0.25 (* 0.95 u))
                          :else (- (* 1.2499 u) 1)))))
    out))

(defn- render [mode input trig]
  (ffirst (h/render processor {:frames (.-length input) :inputs [[input] [trig]]
                               :options {:mode mode}})))

(defn- expected [mode ^js input train]
  (let [n (.-length input)
        spans (pulses train)
        out (js/Float32Array. n)]
    (dotimes [i n]
      (let [[start end] (last (filter #(<= (first %) i) spans))]
        (aset out i (cond (nil? start) 0
                          (= mode "sample") (aget input start)
                          (< i end) (aget input i)
                          :else (aget input (dec end))))))
    out))

(defn- same? [^js a ^js b]
  (every? #(= (aget a %) (aget b %)) (range (.-length b))))

(defspec holds-the-input-from-each-rising-edge 100
  (prop/for-all [train gen-train
                 mode (gen/elements ["sample" "track"])
                 seed gen/nat]
    (let [n (reduce + train)
          input (h/signal {:kind :noise :seed (inc seed)} n)
          out (render mode input (trigger train seed))]
      (same? (.subarray out 0 n) (expected mode input train)))))

(deftest an-unplugged-trigger-holds-the-last-value
  (let [input (h/signal {:kind :noise :seed 3} 2048)
        trig (doto (js/Float32Array. 512) (.fill 1 100 200))
        out (ffirst (h/render processor {:frames 2048 :inputs [[input] [trig]]
                                         :options {:mode "track"} :disconnect-at 1024}))]
    (is (= (aget input 199) (aget out 2047)))))
