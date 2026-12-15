(ns blzr.engine.voice-test
  (:require
   [blzr.engine.runtime :as rt]
   [blzr.engine.voice :as voice]
   [cljs.test :refer-macros [deftest is]]))

;; ── mount-voices: the poly seam ────────────────────────────────────────

(deftest mount-voices-worklet-returns-internal-plan
  (is (= {:strategy :worklet :voices :internal}
         (voice/mount-voices nil {:voicing/strategy :worklet} nil))))

(deftest mount-voices-graph-clone-rejects-empty-graph
  (try
    (voice/mount-voices nil {:voicing/strategy :graph-clone :voicing/voices 4} nil)
    (is false "should have thrown")
    (catch :default e
      (is (map? (ex-data e))))))

(deftest mount-voices-graph-clone-clones-allocates-reconciles-and-unmounts
  (let [ctx   (js/OfflineAudioContext. 1 4410 44100)
        r     (rt/create-runtime ctx)
        graph {:nodes {"midi" {:type :midi :data {}}
                       "osc"  {:type :osc  :data {:frequency 0 :type "sine"}}
                       "amp"  {:type :amp  :data {:gain 0.0
                                                  :automations {:gain {:attack 0.01 :decay 0.05 :sustain 0.5 :release 0.05 :floor 0.0 :peak 0.5}}}}
                       "out"  {:type :out  :data {}}}
               :edges [{:source "midi" :sourceHandle "pitch"     :target "osc" :targetHandle "frequency"}
                       {:source "midi" :sourceHandle "gate"      :target "amp" :targetHandle "gain.gate"}
                       {:source "osc"  :sourceHandle "audio-out" :target "amp" :targetHandle "audio-in"}
                       {:source "amp"  :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]}
        voicing {:voicing/mode :poly :voicing/voices 3 :voicing/strategy :graph-clone :voicing/steal :oldest}
        pool  (voice/mount-voices r voicing graph)]
    (is (= :graph-clone (:strategy pool)))
    (is (= [0 1 2] (:voices pool)))
    (is (= ["midi#0" "midi#1" "midi#2"] (:voice-ids pool)))
    (is (rt/has-node? r "osc#0"))
    (is (rt/has-node? r "osc#2"))
    (is (not (rt/has-node? r "osc#3")))
    (let [v0 ((:note-on! pool) 60 127 10 0.0)
          v1 ((:note-on! pool) 64 100 20 0.0)
          v2 ((:note-on! pool) 67 80  30 0.0)
          v3 ((:note-on! pool) 72 90  40 0.0)]
      (is (= "midi#0" v0))
      (is (= "midi#1" v1))
      (is (= "midi#2" v2))
      (is (= "midi#0" v3) "4th simultaneous note steals oldest slot midi#0")
      (is (= ["midi#1"] ((:note-off! pool) 64 0.05))))
    (let [updated (assoc-in graph [:nodes "osc" :data :type] "triangle")
          diff    ((:reconcile! pool) updated 4)]
      (is (some #(= :set-shared (first %)) diff))
      (is (rt/has-node? r "osc#3"))
      (is (= "triangle" (.-type (rt/get-node r "osc#0")))))
    ((:unmount! pool))
    (is (not (rt/has-node? r "osc#0")))
    (is (not (rt/has-node? r "osc#3")))))

(deftest mount-voices-legato-ties-overlapping-notes
  (let [ctx   (js/OfflineAudioContext. 1 4410 44100)
        r     (rt/create-runtime ctx)
        graph {:nodes {"midi" {:type :midi :data {}}
                       "amp"  {:type :amp  :data {:gain 0.0
                                                  :automations {:gain {:attack 0.01 :decay 0.05 :sustain 0.5 :release 0.05}}}}}
               :edges [{:source "midi" :sourceHandle "gate" :target "amp" :targetHandle "gain.gate"}]}
        pool  (voice/mount-voices r {:voicing/mode :mono :voicing/legato? true :voicing/strategy :graph-clone} graph)
        gain  #(rt/param-timeline r "amp#0" :gain)
        hz    #(js/Math.round (rt/param-value-at r "midi#0" :offset 1.0))]
    ((:note-on! pool) 57 100 0 0.0)
    (let [envelope (gain)]
      ((:note-on! pool) 69 100 1 0.01)
      (is (= 440 (hz)))
      (is (= [] ((:note-off! pool) 69 0.02)))
      (is (= 220 (hz)) "the voice returns to the note still held")
      (is (= envelope (gain)) "tied notes leave the envelope alone"))
    (is (= ["midi#0"] ((:note-off! pool) 57 0.03)))
    ((:unmount! pool))))

(deftest mount-voices-default-returns-single
  (is (= {:strategy :none :voices :single}
         (voice/mount-voices nil {:voicing/strategy nil} nil))))
