(ns blzr.engine.voice.allocation
  "Pure voice allocation. A voice slot is identified by an opaque id.
   State: {voice-id {:note int :active? bool :ts number :held [int]}}, where
   :held lists the notes still pressed under the sounding one of a legato
   voice, oldest first.")

(defn- steal-slot [strategy state voice-ids]
  (let [priority (case strategy
                   :lowest  :note
                   :highest (comp - :note)
                   :ts)]
    (first (sort-by #(priority (get state %)) voice-ids))))

(defn allocate
  "Returns [chosen-voice-id new-state tied?] for an incoming note. Reuses the
   voice already sounding that note, otherwise takes a free slot, otherwise
   steals per policy. Mono mode ignores voice-ids beyond the first.
   With :voicing/legato? a note that lands on the only voice while it sounds is
   tied: the caller changes pitch and leaves the gate open."
  [{:voicing/keys [mode steal legato?]} state voice-ids note ts]
  (let [voice-ids (if (= mode :mono) (take 1 voice-ids) voice-ids)
        active?   #(get-in state [% :active?])
        chosen    (or (first (filter #(and (active? %) (= note (get-in state [% :note]))) voice-ids))
                      (first (remove active? voice-ids))
                      (steal-slot steal state voice-ids))
        tied?     (boolean (and legato? (active? chosen) (= 1 (count voice-ids))))
        previous  (get state chosen)]
    [chosen
     (assoc state chosen
            (cond-> {:note note :active? true :ts ts}
              tied? (assoc :held (filterv #(not= note %)
                                          (conj (vec (:held previous)) (:note previous))))))
     tied?]))

(defn allocate-voices
  "Like `allocate`, but returns a vector of voice ids: every one of `voice-ids`
   in :unison mode, else the one chosen. Unison voices are tied only when all
   of them sound, because a silent one needs its gate opened."
  [{:voicing/keys [mode legato?] :as voicing} state voice-ids note ts]
  (if (= mode :unison)
    (let [ids (vec voice-ids)]
      (if (empty? ids)
        [[] state false]
        (let [tied? (boolean (and legato? (every? #(get-in state [% :active?]) ids)))
              next-state
              (reduce (fn [st id]
                        (let [previous  (get st id)
                              prev-note (when (:active? previous) (:note previous))
                              held      (cond-> (vec (:held previous))
                                          prev-note (conj prev-note))]
                          (assoc st id
                                 (cond-> {:note note :active? true :ts ts}
                                   tied? (assoc :held (filterv #(not= note %) held))))))
                      state
                      ids)]
          [ids next-state tied?])))
    (let [[id next-state tied?] (allocate voicing state voice-ids note ts)]
      [(if id [id] []) next-state (boolean (and id tied?))])))

(defn unison-detune-cents
  "Symmetric detune offset in cents for voice `voice-index` of `voice-count`
   spread across `detune-cents`."
  [detune-cents voice-index voice-count]
  (if (or (nil? detune-cents) (zero? detune-cents) (<= voice-count 1))
    0.0
    (* (double detune-cents) (- (/ (double voice-index) (dec voice-count)) 0.5))))

(defn release
  "Returns [released-ids new-state resumed-ids]. A voice playing `note` goes
   inactive, unless it holds earlier notes: then it resumes the latest of them."
  [state note]
  (reduce-kv
   (fn [[released state resumed :as result] id {:keys [active? held] :as voice}]
     (cond
       (not active?)
       result

       (not= note (:note voice))
       (if (seq held)
         [released (assoc-in state [id :held] (filterv #(not= note %) held)) resumed]
         result)

       (seq held)
       [released (assoc state id (assoc voice :note (peek held) :held (pop held))) (conj resumed id)]

       :else
       [(conj released id) (assoc-in state [id :active?] false) resumed]))
   [[] state []]
   state))
