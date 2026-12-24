(ns blzr.engine.worklet.seed-node-test
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.dsp.envelope :as envelope]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(defn- processor [file]
  (:class (h/load-processor
           (.readFileSync fs (str "resources/blzr/engine/worklets/" file) "utf8")
           {:sample-rate 48000})))

(def ^:private noise (processor "noise-processor.js"))
(def ^:private granular (processor "granular-processor.js"))
(def ^:private lfo (processor "lfo-processor.js"))
(def ^:private supersaw (processor "supersaw-processor.js"))

(def ^:private source (h/signal {:kind :noise :seed 5} 48000))

(defn- render-noise [options]
  (ffirst (h/render noise {:frames 1024 :inputs [] :options options})))

(defn- render-granular [options]
  (h/render granular {:frames 4096 :inputs [] :output-channels [2] :options options
                      :params {:density 200 :grainMs 20 :scanSpray 0.5 :panSpray 1}
                      :messages [{:type "sample" :data source :frames 48000}
                                 {:type "envelope" :table (envelope/tukey-envelope {})}]}))

(defn- render-lfo [shape options]
  (ffirst (h/render lfo {:frames 48000 :inputs [nil nil] :params {:rate 50}
                         :options (assoc options :shape shape)})))

(defn- render-supersaw [options]
  (ffirst (h/render supersaw {:frames 1024 :inputs [] :output-channels [2] :options options})))

(defn- same? [^js a ^js b]
  (and (= (.-length a) (.-length b))
       (every? #(= (aget a %) (aget b %)) (range (.-length a)))))

(defn- same-render? [a b]
  (every? true? (map same? (apply concat a) (apply concat b))))

(deftest noise-repeats-with-a-seed
  (is (same? (render-noise {:seed 7}) (render-noise {:seed 7})))
  (is (not (same? (render-noise {:seed 7}) (render-noise {:seed 8}))))
  (testing "without a seed it is still noise"
    (is (> (h/rms (render-noise {})) 0.1))))

(deftest granular-repeats-with-a-seed
  (is (same-render? (render-granular {:seed 7}) (render-granular {:seed 7})))
  (is (not (same-render? (render-granular {:seed 7}) (render-granular {:seed 8}))))
  (testing "without a seed it still sounds"
    (is (> (h/rms (ffirst (render-granular {}))) 0.01))))

(deftest random-lfo-shapes-repeat-with-a-seed
  (doseq [shape ["s&h" "random"]]
    (testing shape
      (is (same? (render-lfo shape {:seed 7}) (render-lfo shape {:seed 7})))
      (is (not (same? (render-lfo shape {:seed 7}) (render-lfo shape {:seed 8}))))
      (is (> (h/rms (render-lfo shape {})) 0.1) "without a seed it still moves"))))

(deftest supersaw-phases-repeat
  (is (same? (render-supersaw {}) (render-supersaw {})) "fixed phases without a seed")
  (is (same? (render-supersaw {:seed 7}) (render-supersaw {:seed 7})))
  (is (not (same? (render-supersaw {:seed 7}) (render-supersaw {:seed 8})))))
