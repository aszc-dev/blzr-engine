(ns blzr.engine.voice
  (:require [blzr.engine.reconcile :as reconcile]
            [blzr.engine.runtime :as rt]))

;; A voice slot is identified by an opaque id (blzr uses node ids today).
;; State: {voice-id -> {:note int :active? bool :ts number}}

(defn- free-slot [state voice-ids]
  (first (remove #(get-in state [% :active?]) voice-ids)))

(defn- steal-policy [strategy state voice-ids]
  (let [active (filter #(get-in state [% :active?]) voice-ids)]
    (case strategy
      :oldest      (first (sort-by #(get-in state [% :ts] 0) voice-ids))
      :round-robin (first (sort-by #(get-in state [% :ts] 0) voice-ids))
      :lowest      (if (seq active)
                     (apply min-key #(get-in state [% :note] 999) active)
                     (first voice-ids))
      :highest     (if (seq active)
                     (apply max-key #(get-in state [% :note] -1) active)
                     (first voice-ids))
      (first voice-ids))))

(defn allocate
  "Pure. Given voicing config, current state, ordered voice-ids, and an
   incoming note+ts, return [chosen-voice-id new-state]. Retriggers the
   same-note voice if already sounding (avoids double-trigger); otherwise
   takes a free slot; otherwise steals per policy. Mono mode ignores
   voice-ids beyond the first."
  [{:voicing/keys [mode steal] :or {steal :oldest}} state voice-ids note ts]
  (let [voice-ids (if (= mode :mono) (take 1 voice-ids) voice-ids)
        existing (first (filter #(and (get-in state [% :active?])
                                      (= note (get-in state [% :note]))) voice-ids))
        chosen (or existing (free-slot state voice-ids) (steal-policy steal state voice-ids))]
    [chosen (assoc state chosen {:note note :active? true :ts ts})]))

(defn release
  "Pure. Marks all voices playing `note` inactive. Returns [released-ids new-state]."
  [state note]
  (let [ids (for [[id v] state :when (and (:active? v) (= note (:note v)))] id)]
    [ids (reduce (fn [s id] (assoc-in s [id :active?] false)) state ids)]))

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
          midi-ref    (atom midi-id)]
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
                      (let [ids (voice-ids-for @midi-ref @voice-count)
                            [chosen next-st] (allocate voicing @voice-state ids note ts)]
                        (reset! voice-state next-st)
                        (when (and rt chosen @midi-ref)
                          (let [freq (midi->freq note)
                                vel  (/ (double (or velocity 127)) 127.0)]
                            (rt/set-param! rt (cond-> {:id chosen :param :offset :value freq}
                                                (some? at) (assoc :at at)))
                            (rt/set-aux-param! rt (cond-> {:id chosen :aux-key :gate :value 1.0}
                                                    (some? at) (assoc :at at)))
                            (rt/set-aux-param! rt (cond-> {:id chosen :aux-key :velocity :value vel}
                                                    (some? at) (assoc :at at)))
                            (rt/emit-event! rt (cond-> {:source-id chosen
                                                        :source-handle :gate
                                                        :kind :gate-on
                                                        :velocity vel}
                                                 (some? at) (assoc :at at)))))
                        chosen)))
       :note-off!  (fn note-off!
                     ([note] (note-off! note nil))
                     ([note at]
                      (let [[released next-st] (release @voice-state note)]
                        (reset! voice-state next-st)
                        (when (and rt @midi-ref)
                          (doseq [cid released]
                            (rt/set-aux-param! rt (cond-> {:id cid :aux-key :gate :value 0.0}
                                                    (some? at) (assoc :at at)))
                            (rt/emit-event! rt (cond-> {:source-id cid
                                                        :source-handle :gate
                                                        :kind :gate-off}
                                                 (some? at) (assoc :at at)))))
                        (vec released))))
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
