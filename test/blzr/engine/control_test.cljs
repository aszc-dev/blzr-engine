(ns blzr.engine.control-test
  "The runtime wires the worklets' extra handles: the Sample & Hold trigger
   input, the Comparator trigger output, and the VCO's FM and sync inputs and
   its four outputs."
  (:require [cljs.test :refer [deftest is async]]
            [blzr.engine.runtime :as rt]))

(def ^:private sr 44100)
(def ^:private frames (* sr 0.5))

(defn- render!
  "Mounts `nodes` and `edges` with an output fed from `source`'s `handle`, and
   resolves to channel 0."
  [nodes edges [source handle]]
  (let [offline (js/OfflineAudioContext. 1 frames sr)
        r (rt/create-runtime offline)
        flow {:nodes (assoc nodes "out" {:type "out" :data {}})
              :edges (conj edges {:source source :sourceHandle handle
                                  :target "out" :targetHandle "audio-in"})}]
    (-> (rt/register-worklets! r)
        (.then (fn [r'] (rt/mount! r' flow) (.startRendering offline)))
        (.then #(.getChannelData % 0)))))

(defn- changes [^js ch]
  (count (filter #(not= (aget ch %) (aget ch (dec %))) (range 1 (.-length ch)))))

(defn- mean [^js ch]
  (/ (reduce + (array-seq ch)) (.-length ch)))

(deftest sample-and-hold-steps-at-the-trigger-rate
  (async done
    (-> (render! {"ramp" {:type "osc" :data {:frequency 3 :type "sawtooth"}}
                  "clk" {:type "osc" :data {:frequency 40 :type "square"}}
                  "sh" {:type "hold" :data {:mode "sample"}}}
                 [{:source "ramp" :sourceHandle "audio-out" :target "sh" :targetHandle "audio-in"}
                  {:source "clk" :sourceHandle "audio-out" :target "sh" :targetHandle "trig"}]
                 ["sh" "audio-out"])
        (.then (fn [ch]
                 (is (<= 19 (changes ch) 21) "one step per trigger cycle over 0.5 s")
                 (done))))))

(deftest comparator-outputs-a-gate-and-a-trigger
  (async done
    (let [nodes {"src" {:type "osc" :data {:frequency 100 :type "sine"}}
                 "cmp" {:type "cmp" :data {:threshold 0 :hysteresis 0.01 :length 1}}}
          edges [{:source "src" :sourceHandle "audio-out" :target "cmp" :targetHandle "audio-in"}]]
      (-> (js/Promise.all #js [(render! nodes edges ["cmp" "gate"])
                               (render! nodes edges ["cmp" "trig"])])
          (.then (fn [[gate trig]]
                   (is (< 0.48 (mean gate) 0.52) "high half of each cycle")
                   (is (< 0.09 (mean trig) 0.11) "1 ms of each 10 ms cycle")
                   (done)))))))

(defn- rising-crossings [^js ch]
  (count (filter #(and (<= (aget ch (dec %)) 0) (pos? (aget ch %))) (range 1 (.-length ch)))))

(deftest vco-outputs-each-wave-and-takes-sync-and-fm
  (async done
    (let [vco {:type "vco" :data {:frequency 220 :pw 0.25}}
          free (fn [handle] (render! {"vco" vco} [] ["vco" handle]))
          synced (render! {"vco" (assoc-in vco [:data :frequency] 330)
                           "master" {:type "osc" :data {:frequency 100 :type "square"}}}
                          [{:source "master" :sourceHandle "audio-out" :target "vco" :targetHandle "sync"}]
                          ["vco" "sine"])
          doubled (render! {"vco" (assoc-in vco [:data :index] 1)
                            "dc" {:type "const" :data {:offset 1}}}
                           [{:source "dc" :sourceHandle "audio-out" :target "vco" :targetHandle "fm"}]
                           ["vco" "sine"])]
      (-> (js/Promise.all #js [(free "audio-out") (free "pulse") (free "tri") (free "sine") synced doubled])
          (.then (fn [[saw pulse tri sine synced doubled]]
                   (doseq [ch [saw tri sine]]
                     (is (<= 109 (rising-crossings ch) 111) "220 Hz over 0.5 s"))
                   (is (< -0.52 (mean pulse) -0.48) "pulse width 0.25 has mean 2·0.25 − 1")
                   (is (<= 149 (rising-crossings synced) 151) "three whole slave cycles per master period, not 165 free-running")
                   (is (<= 219 (rising-crossings doubled) 221) "FM of +1 at index 1 doubles the pitch")
                   (done)))))))
