(ns blzr.engine.ladder-test
  (:require [cljs.test :refer [deftest is async]]
            [blzr.engine.runtime :as rt]))

(def ^:private sr 44100)
(def ^:private frames (* sr 0.4))

(defn- rms-db
  "RMS of the second half of `ch` in dB, past the filter's settling."
  [ch]
  (let [from (quot (.-length ch) 2)
        n (- (.-length ch) from)
        sum (loop [i from acc 0.0]
              (if (< i (.-length ch))
                (recur (inc i) (+ acc (* (aget ch i) (aget ch i))))
                acc))]
    (* 20 (js/Math.log10 (max 1e-12 (js/Math.sqrt (/ sum n)))))))

(defn- render!
  "Mounts `nodes` plus a ladder (id \"lad\") whose `tap` feeds the output,
   lets `before-render` touch the mounted runtime, and resolves to channel 0."
  [{:keys [ladder tap nodes edges before-render]}]
  (let [offline (js/OfflineAudioContext. 1 frames sr)
        r (rt/create-runtime offline)
        flow {:nodes (assoc nodes
                            "lad" {:type "ladder" :data ladder}
                            "out" {:type "out" :data {}})
              :edges (conj (or edges [])
                           {:source "lad" :sourceHandle (or tap "audio-out")
                            :target "out" :targetHandle "audio-in"})}]
    (-> (rt/register-worklets! r)
        (.then (fn [r']
                 (rt/mount! r' flow)
                 (when before-render (before-render r' offline))
                 (.startRendering offline)))
        (.then #(.getChannelData % 0)))))

(defn- sine-gain-db
  "Ladder gain in dB for a sine of `freq` Hz at peak `amplitude`."
  [ladder freq amplitude & [tap]]
  (-> (render! {:ladder ladder
                :tap tap
                :nodes {"src" {:type "osc" :data {:frequency freq :type "sine"}}
                        "lvl" {:type "amp" :data {:gain amplitude}}}
                :edges [{:source "src" :sourceHandle "audio-out" :target "lvl" :targetHandle "audio-in"}
                        {:source "lvl" :sourceHandle "audio-out" :target "lad" :targetHandle "audio-in"}]})
      (.then (fn [ch] (- (rms-db ch) (* 20 (js/Math.log10 (/ amplitude (js/Math.sqrt 2)))))))))

(defn- all [& promises] (js/Promise.all (into-array promises)))

(deftest saturation-compresses-the-resonance-peak
  (async done
    (-> (all (sine-gain-db {:mode "diode" :frequency 1000 :resonance 0.9} 1000 0.01)
             (sine-gain-db {:mode "diode" :frequency 1000 :resonance 0.9} 1000 1.0)
             (sine-gain-db {:mode "transistor" :frequency 1000 :resonance 0.9} 1000 0.01)
             (sine-gain-db {:mode "transistor" :frequency 1000 :resonance 0.9} 1000 1.0))
        (.then (fn [[diode-quiet diode-loud transistor-quiet transistor-loud]]
                 (is (> (- diode-quiet diode-loud) 6))
                 (is (> (- transistor-quiet transistor-loud) 6))
                 (done))))))

(deftest taps-fall-off-one-pole-apart
  (async done
    (-> (all (sine-gain-db {:mode "transistor" :frequency 500} 2000 0.1 "lp1")
             (sine-gain-db {:mode "transistor" :frequency 500} 2000 0.1 "lp2")
             (sine-gain-db {:mode "transistor" :frequency 500} 2000 0.1 "audio-out"))
        (.then (fn [[lp1 lp2 lp4]]
                 (is (< 8 (- lp1 lp2) 16))
                 (is (> (- lp1 lp4) 25))
                 (done))))))

(deftest detune-moves-the-cutoff-in-cents
  (async done
    (-> (all (sine-gain-db {:mode "transistor" :frequency 1000 :detune 1200 :resonance 0.5} 2000 0.1)
             (sine-gain-db {:mode "transistor" :frequency 2000 :resonance 0.5} 2000 0.1))
        (.then (fn [[detuned direct]]
                 (is (< (js/Math.abs (- detuned direct)) 0.5))
                 (done))))))

(defn- impulse-tail-db [mode]
  (render! {:ladder {:mode mode :frequency 1000 :resonance 1}
            :before-render
            (fn [r offline]
              (let [buf (.createBuffer offline 1 1 sr)
                    src (.createBufferSource offline)]
                (aset (.getChannelData buf 0) 0 1)
                (set! (.-buffer src) buf)
                (.connect src (rt/get-node r "lad"))
                (.start src 0)))}))

(defn- tail-sign-changes [^js ch]
  (count (filter #(not= (pos? (aget ch %)) (pos? (aget ch (dec %))))
                 (range (inc (quot (.-length ch) 2)) (.-length ch)))))

;; The diode's 10 Hz feedback highpass leaves a real closed-loop pole near
;; 10 / (1 + k) Hz: its impulse tail recovers slowly, without crossing zero.
(deftest only-the-transistor-ladder-self-oscillates
  (async done
    (-> (all (impulse-tail-db "transistor") (impulse-tail-db "diode"))
        (.then (fn [[transistor diode]]
                 (is (> (rms-db transistor) -40))
                 (is (> (tail-sign-changes transistor) 100))
                 (is (zero? (tail-sign-changes diode)))
                 (is (< (rms-db diode) -80))
                 (done))))))

(defn- swept-noise [mode]
  (render! {:ladder {:mode mode :frequency 20 :resonance 1 :drive 5}
            :nodes {"src" {:type "noise" :data {:type "white"}}}
            :edges [{:source "src" :sourceHandle "audio-out" :target "lad" :targetHandle "audio-in"}]
            :before-render
            (fn [r _]
              (doto (.get (.-parameters (rt/get-node r "lad")) "frequency")
                (.setValueAtTime 20 0)
                (.exponentialRampToValueAtTime 20000 0.4)))}))

(deftest full-resonance-sweep-stays-bounded
  (async done
    (-> (all (swept-noise "transistor") (swept-noise "diode"))
        (.then (fn [chs]
                 (doseq [ch chs]
                   (let [peak (areduce ch i m 0 (js/Math.max m (js/Math.abs (aget ch i))))]
                     (is (js/isFinite peak))
                     (is (< peak 2))))
                 (done))))))
