(ns blzr.engine.worklet.supersaw-contract-node-test
  "What `:supersaw` claims: the pitch of the centre voice, seven voices up to
   110 cents apart, band-limiting, a level near one saw, and a stereo image
   that widens with `width`."
  (:require [cljs.test :refer [deftest is testing]]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private source
  (.readFileSync fs "resources/blzr/engine/worklets/supersaw-processor.js" "utf8"))

(def ^:private processor
  (memoize #(:class (h/load-processor source {:sample-rate %}))))

(def ^:private rates [44100 48000 96000])

(defn- render
  "Left and right."
  [sr seconds params]
  (let [frames (* seconds sr)]
    (mapv #(.subarray % 0 frames)
          (first (h/render (processor sr) {:frames frames :inputs [] :params params
                                           :output-channels [2]})))))

(defn- amplitude [^js a f sr]
  (/ (* 2 (js/Math.pow 10 (/ (h/magnitude-db a f sr) 20))) (.-length a)))

(defn- inharmonic-db
  "Power of `a` outside the harmonics of `f0` and DC, against its total."
  [^js a f0 sr]
  (let [total (js/Math.pow (h/rms a) 2)
        dc (js/Math.pow (h/mean a) 2)
        harmonics (reduce + (for [k (range 1 (js/Math.ceil (/ sr 2 f0)))]
                              (/ (js/Math.pow (amplitude a (* k f0) sr) 2) 2)))]
    (* 10 (js/Math.log10 (/ (max 1e-30 (- total dc harmonics)) total)))))

(deftest at-no-spread-every-voice-sounds-the-same-pitch
  (doseq [sr rates
          [frequency detune] [[220 0] [440 700]]
          mix [0 1]]
    (testing (str sr " Hz, " frequency " Hz, " detune " ct, mix " mix)
      (let [[left] (render sr 1 {:frequency frequency :detune detune :spread 0 :mix mix})
            f0 (* frequency (js/Math.pow 2 (/ detune 1200)))]
        (is (< (inharmonic-db left (js/Math.round f0) sr) (if (zero? detune) -15 0)))
        (when (zero? mix)
          (is (< (js/Math.abs (dec (/ (amplitude left f0 sr) (/ 2 js/Math.PI)))) 0.02)))))))

(deftest the-outer-pair-sits-110-cents-out-at-full-spread
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [f0 2000
            [left] (render sr 2 {:frequency f0 :spread 1 :mix 1 :width 0})
            voice (/ 2 js/Math.PI (js/Math.sqrt 7))]
        (doseq [cents [-110 (* -110 0.575) (* -110 0.1813) 0 (* 110 0.1813) (* 110 0.575) 110]]
          (is (< (js/Math.abs (dec (/ (amplitude left (* f0 (js/Math.pow 2 (/ cents 1200))) sr) voice))) 0.06)
              (str cents " cents")))))))

(deftest a-single-saw-is-band-limited
  (doseq [sr rates
          f0 [1001 2503 5003]]
    (testing (str f0 " Hz at " sr)
      (let [[left] (render sr 1 {:frequency f0 :mix 0})
            naive (js/Float32Array. sr)]
        (dotimes [i sr] (aset naive i (dec (* 2 (mod (/ (* i f0) sr) 1)))))
        (is (< (inharmonic-db left f0 sr) (- (inharmonic-db naive f0 sr) 10)))))))

(deftest the-level-stays-near-one-saw
  (doseq [sr [44100 96000]
          mix [0 0.25 0.5 0.75 1]
          spread [0.4 0.9]]
    (testing (str sr " Hz, mix " mix ", spread " spread)
      (doseq [channel (render sr 4 {:frequency 220 :mix mix :spread spread})]
        (is (< (js/Math.abs (* 20 (js/Math.log10 (/ (h/rms channel) (/ 1 (js/Math.sqrt 3)))))) 1.5))
        (is (<= (h/peak channel) (js/Math.sqrt 7)))))))

(defn- correlation [^js a ^js b]
  (let [n (.-length a)
        dot (fn [^js x ^js y] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s (* (aget x i) (aget y i)))) s)))]
    (/ (dot a b) (js/Math.sqrt (* (dot a a) (dot b b))))))

(deftest width-decorrelates-the-channels
  (doseq [sr rates]
    (testing (str sr " Hz")
      (let [values (for [width [0 0.25 0.5 0.75 1]
                         :let [[left right] (render sr 2 {:frequency 220 :spread 0.6 :mix 1 :width width})]]
                     (correlation left right))]
        (is (< (js/Math.abs (dec (first values))) 1e-9))
        (is (apply > values))
        (is (< (last values) 0.5))))))
