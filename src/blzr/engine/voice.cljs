(ns blzr.engine.voice
  (:require [blzr.engine.reconcile :as reconcile]
            [blzr.engine.runtime :as rt]
            [blzr.engine.voice.allocation :as allocation]))

;; ---- mount-voices: the poly seam --------------------------------------

(defmulti mount-voices
  "runtime + voicing + graph -> a voice plan the binder uses to route note
   events. Dispatch on :voicing/strategy."
  {:arglists '([rt voicing graph])}
  (fn [_rt voicing _graph] (:voicing/strategy voicing)))

(defmethod mount-voices :worklet [_rt _voicing _graph]
  {:strategy :worklet :voices :internal})

(defn- midi->freq [note]
  (* 440.0 (js/Math.pow 2.0 (/ (- (double note) 69.0) 12.0))))

(defn- set-pitch! [rt id note detune-cents at]
  (rt/set-param! rt {:id id
                     :param :offset
                     :value (* (midi->freq note) (js/Math.pow 2.0 (/ detune-cents 1200.0)))
                     :at at})
  (rt/set-aux-param! rt {:id id
                         :aux-key :voct
                         :value (+ (/ (- note 60) 12.0) (/ detune-cents 1200.0))
                         :at at}))

(defn- template-nodes [graph]
  (let [nodes (:nodes graph)]
    (cond
      (map? nodes) (map (fn [[id n]] (assoc n :id id)) nodes)
      (sequential? nodes) nodes
      :else [])))

(defn- find-midi-node-id [graph]
  (some (fn [n]
          (when (= :midi (keyword (:type n)))
            (:id n)))
        (template-nodes graph)))

(defn- voice-ids-for [midi-id n]
  (let [base (or midi-id "voice")]
    (mapv #(reconcile/clone-id base %) (range n))))

(defmethod mount-voices :graph-clone [rt voicing graph]
  (let [nodes (seq (template-nodes graph))]
    (when-not nodes
      (throw (ex-info "graph-clone polyphony requires a non-empty voice template graph"
                      {:voicing voicing})))
    (let [initial-n   (max 1 (long (or (:voicing/voices voicing) 1)))
          midi-id     (find-midi-node-id graph)
          ops         (reconcile/plan nil graph 0 initial-n)
          template    (atom graph)
          voice-count (atom initial-n)
          voice-state (atom {})
          midi-ref    (atom midi-id)
          pressure    (atom 0.0)
          mod-wheel   (atom 0.0)
          voice-ids   #(voice-ids-for @midi-ref @voice-count)
          detune-of   (fn [id]
                        (if (= :unison (:voicing/mode voicing))
                          (allocation/unison-detune-cents (:voicing/detune voicing)
                                                          (.indexOf (voice-ids) id)
                                                          @voice-count)
                          0.0))
          press!      (fn [ids value at]
                        (when (and rt @midi-ref)
                          (doseq [id ids]
                            (rt/set-aux-param! rt {:id id :aux-key :aftertouch :value value :at at}))))
          turn!       (fn [ids value at]
                        (when (and rt @midi-ref)
                          (doseq [id ids]
                            (rt/set-aux-param! rt {:id id :aux-key :mod-wheel :value value :at at}))))]
      (when rt
        (reconcile/apply-plan! rt ops initial-n))
      {:strategy   :graph-clone
       :voices     (vec (range initial-n))
       :voice-ids  (voice-ids-for midi-id initial-n)
       :midi-node  midi-id
       :ops        ops
       :voicing    voicing
       :state      voice-state
       :note-on!   (fn note-on!
                     ([note velocity] (note-on! note velocity (.now js/Date) nil))
                     ([note velocity ts] (note-on! note velocity ts nil))
                     ([note velocity ts at]
                      (let [[chosen next-st tied?] (allocation/allocate-voices voicing @voice-state (voice-ids) note ts)]
                        (reset! voice-state next-st)
                        (when (and rt @midi-ref)
                          (let [vel (/ (double (or velocity 127)) 127.0)]
                            (doseq [id chosen]
                              (set-pitch! rt id note (detune-of id) at)
                              (rt/set-aux-param! rt {:id id :aux-key :velocity :value vel :at at})
                              (when-not tied?
                                (press! [id] @pressure at)
                                (turn! [id] @mod-wheel at)
                                (rt/pulse-aux! rt {:id id :aux-key :trig :at at})
                                (rt/set-aux-param! rt {:id id :aux-key :gate :value 1.0 :at at})
                                (rt/emit-event! rt {:source-id id
                                                    :source-handle :gate
                                                    :kind :gate-on
                                                    :velocity vel
                                                    :at at})))))
                        (first chosen))))
       :note-off!  (fn note-off!
                     ([note] (note-off! note nil))
                     ([note at]
                      (let [[released next-st resumed] (allocation/release @voice-state note)]
                        (reset! voice-state next-st)
                        (when (and rt @midi-ref)
                          (doseq [id resumed]
                            (set-pitch! rt id (get-in next-st [id :note]) (detune-of id) at))
                          (doseq [id released]
                            (rt/set-aux-param! rt {:id id :aux-key :gate :value 0.0 :at at})
                            (rt/emit-event! rt {:source-id id
                                                :source-handle :gate
                                                :kind :gate-off
                                                :at at})))
                        released)))
       ;; Aftertouch from 0 to 1: of the whole channel, or of one key.
       :pressure!  (fn pressure!
                     ([value] (pressure! value nil))
                     ([value at]
                      (reset! pressure value)
                      (press! (voice-ids) value at)))
       ;; Mod wheel (CC 1) from 0 to 1, of the whole channel.
       :mod-wheel! (fn mod-wheel!
                     ([value] (mod-wheel! value nil))
                     ([value at]
                      (reset! mod-wheel value)
                      (turn! (voice-ids) value at)))
       :key-pressure! (fn key-pressure!
                        ([note value] (key-pressure! note value nil))
                        ([note value at]
                         (press! (for [[id voice] @voice-state
                                       :when (and (:active? voice) (= note (:note voice)))]
                                   id)
                                 value at)))
       :reconcile! (fn reconcile!
                     ([next-graph] (reconcile! next-graph @voice-count))
                     ([next-graph next-n]
                      (let [next-n (max 0 (long next-n))
                            diff   (reconcile/plan @template next-graph @voice-count next-n)]
                        (when rt
                          (reconcile/apply-plan! rt diff next-n))
                        (reset! template next-graph)
                        (reset! voice-count next-n)
                        (reset! midi-ref (find-midi-node-id next-graph))
                        diff)))
       :unmount!   (fn []
                     (let [diff (reconcile/plan @template nil @voice-count 0)]
                       (when rt
                         (reconcile/apply-plan! rt diff 0))
                       (reset! template nil)
                       (reset! voice-count 0)
                       (reset! voice-state {})
                       diff))})))

(defmethod mount-voices :default [_rt _voicing _graph]
  {:strategy :none :voices :single})
