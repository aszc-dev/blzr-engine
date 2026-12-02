(ns blzr.engine.runtime-automation-test
  "Verifies per-param automation timelines wired into blzr.engine.runtime:
   trigger, mid-attack release, knob interruption with continuity, OSC ramp
   sharing the same mirror, and timeline cleanup."
  (:require [blzr.engine.automation :as auto]
            [blzr.engine.runtime :as rt]
            [cljs.test :refer [deftest is async]]))

(def ^:private sr 48000)

(def ^:private const->out
  {:nodes {"c" {:type "const" :data {:offset 0}}
           "out" {:type "out" :data {}}}
   :edges [{:source "c" :sourceHandle "audio-out" :target "out" :targetHandle "audio-in"}]})

(defn- close? [want got tol]
  (<= (js/Math.abs (- want got)) tol))

(deftest adsr-trigger-and-mid-attack-release-match-rendered-audio
  (async done
    (let [offline (js/OfflineAudioContext. 1 (* 0.5 sr) sr)
          r       (rt/mount! (rt/create-runtime offline) const->out)
          env     (auto/adsr {:attack 0.04 :decay 0.1 :sustain 0.5 :release 0.15})]
      (rt/trigger-param! r {:id "c" :param :offset :program env :at 0.05})
      (rt/release-param! r {:id "c" :param :offset :program env :at 0.07})
      (.then (.startRendering offline)
             (fn [buf]
               (let [ch (.getChannelData buf 0)
                     sample #(aget ch (js/Math.round (* % sr)))]
                 (is (close? 0.0 (sample 0.02) 1e-4) "silent before trigger")
                 (is (close? 0.25 (sample 0.06) 2e-3) "quarter-way up attack")
                 (is (close? 0.5 (sample 0.07) 2e-3) "held at halfway on mid-attack release")
                 (doseq [t [0.07 0.09 0.12 0.2 0.4]]
                   (is (close? (rt/param-value-at r "c" :offset t) (sample t) 2e-3)
                       (str "rendered matches mirror at t=" t)))
                 (done)))))))

(deftest knob-move-interrupts-running-envelope-with-continuity
  (async done
    (let [offline (js/OfflineAudioContext. 1 (* 0.4 sr) sr)
          r       (rt/mount! (rt/create-runtime offline) const->out)
          env     (auto/adsr {:attack 0.1 :decay 0.2 :sustain 0.8 :release 0.2})]
      (rt/trigger-param! r {:id "c" :param :offset :program env :at 0.0})
      (rt/set-param! r {:id "c" :param :offset :value 0.2 :at 0.05})
      (.then (.startRendering offline)
             (fn [buf]
               (let [ch (.getChannelData buf 0)
                     sample #(aget ch (js/Math.round (* % sr)))]
                 (is (close? 0.5 (sample 0.05) 2e-3) "continuous handoff at t=0.05")
                 (is (close? (rt/param-value-at r "c" :offset 0.07) (sample 0.07) 2e-3)
                     "tracks smoothed knob toward target")
                 (is (close? 0.2 (sample 0.35) 2e-3) "settles at knob target")
                 (done)))))))

(deftest schedule-param-ramp-shares-timeline-mirror
  (async done
    (let [offline (js/OfflineAudioContext. 1 (* 0.3 sr) sr)
          r       (rt/mount! (rt/create-runtime offline) const->out)]
      (rt/schedule-param-ramp! r {:id "c" :param :offset
                                  :schedule [{:at 0.02 :value 0.0}
                                             {:at 0.12 :value 1.0}
                                             {:at 0.22 :value 0.2}]})
      (.then (.startRendering offline)
             (fn [buf]
               (let [ch (.getChannelData buf 0)
                     sample #(aget ch (js/Math.round (* % sr)))]
                 (doseq [t [0.02 0.07 0.12 0.17 0.22 0.28]]
                   (is (close? (rt/param-value-at r "c" :offset t) (sample t) 2e-3)
                       (str "ramp matches mirror at t=" t)))
                 (done)))))))

(deftest lifecycle-ops-clear-timelines
  (let [offline (js/OfflineAudioContext. 1 128 sr)
        r       (rt/mount! (rt/create-runtime offline) const->out)]
    (rt/set-param! r {:id "c" :param :offset :value 0.5 :at 0})
    (is (some? (rt/param-timeline r "c" :offset)))
    (rt/destroy-node! r "c")
    (is (nil? (rt/param-timeline r "c" :offset)))
    (rt/mount! r const->out)
    (rt/set-param! r {:id "c" :param :offset :value 0.5 :at 0})
    (rt/reset-graph! r)
    (is (nil? (rt/param-timeline r "c" :offset)))))
