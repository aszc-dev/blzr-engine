(ns blzr.engine.automation
  "AudioParam automation as data, and a pure mirror of one AudioParam's
   timeline.

   A program is a vector of AudioParam calls, named and ordered as in the IDL,
   with times relative to its trigger:

     [[:setValueAtTime 0 0] [:linearRampToValueAtTime 1 0.01] [:setTargetAtTime 0.6 0.01 0.07]]

   Every write to an automated param goes through `write`: hold the timeline at
   `t` (cancelAndHoldAtTime), pin the held value, then insert the new events in
   time order. Trigger, release and a knob move are all writes. Because writes
   only ever append after a hold, the mirror below follows the spec's
   evaluation rules and `value-at` is what the browser renders; `write` also
   rewrites the two degenerate spellings where Chrome departs from the spec
   (see `canonical`). The Karma lane renders random programs in Chrome and
   compares them with `value-at`. The browser edge replays the calls `write`
   returns; nothing else touches the param.

   Times in a program are relative; `shift` maps them through `time->sec`
   (identity: seconds), so a tempo-aware mapping (beats) plugs in there without
   touching the core.")

;; ---- vocabulary ----------------------------------------------------------------
;; Argument order of the IDL methods (checked against webaudio.edn by a test).

(def idl-methods
  {:setValueAtTime               [:value :startTime]
   :linearRampToValueAtTime      [:value :endTime]
   :exponentialRampToValueAtTime [:value :endTime]
   :setTargetAtTime              [:target :startTime :timeConstant]
   :setValueCurveAtTime          [:values :startTime :duration]
   :cancelScheduledValues        [:cancelTime]
   :cancelAndHoldAtTime          [:cancelTime]})

(def ^:private time-arg
  (into {} (for [[m args] idl-methods]
             [m (first (keep-indexed #(when (#{:startTime :endTime :cancelTime} %2) %1) args))])))

(defn call-time [[m & args]] (nth args (time-arg m)))

(defn shift
  "A relative program as absolute calls for a trigger at `t0` (seconds).
   `time->sec` maps a program time to a seconds offset; identity by default."
  ([t0 program] (shift t0 identity program))
  ([t0 time->sec program]
   (mapv (fn [[m & args]]
           (let [i (time-arg m)]
             (into [m] (map-indexed (fn [j a]
                                      (cond (= j i) (+ t0 (time->sec a))
                                            (and (= m :setValueCurveAtTime) (= j 2)) (time->sec a)
                                            :else a)))
                   args)))
         program)))

;; ---- rules -------------------------------------------------------------------

(defn- finite? [x] (and (number? x) #?(:clj (Double/isFinite (double x)) :cljs (js/isFinite x))))

(defn call-error
  "nil, or the spec's reason a single call would throw."
  [[m & args :as call]]
  (cond
    (not (contains? idl-methods m))             :unknown-method
    (not= (count args) (count (idl-methods m))) :arity
    :else
    (let [t (call-time call)]
      (cond
        (not (finite? t))                                              :non-finite-time
        (neg? t)                                                       :negative-time
        (and (= m :exponentialRampToValueAtTime) (zero? (first args))) :exponential-to-zero
        (and (= m :setTargetAtTime) (neg? (nth args 2)))               :negative-time-constant
        (and (= m :setValueCurveAtTime) (< (count (first args)) 2))    :curve-too-short
        (and (= m :setValueCurveAtTime) (not (pos? (nth args 2))))     :curve-duration))))

(defn program-error
  "nil for a program in canonical form whose calls the browser accepts: no
   cancels (a program writes, `write` holds), times in order, no event inside a
   curve. Sorting is ours; the browser would sort on insert."
  [program]
  (let [times (map call-time program)]
    (or (some call-error program)
        (when (some (comp #{:cancelScheduledValues :cancelAndHoldAtTime} first) program) :cancel-in-program)
        (when (not= times (sort times)) :unsorted)
        (some (fn [[m _ t d]]
                (when (and (= m :setValueCurveAtTime) (some #(< t % (+ t d)) times)) :event-inside-curve))
              program))))

;; ---- timeline ------------------------------------------------------------------
;; {:value v :events [...]} where :value is the intrinsic value before the first
;; event and each event is a map {:type :time ...}; a ramp's :time is its end.

(defn timeline [value] {:value value :events []})

(defn- call->event [[m a b c]]
  (case m
    :setValueAtTime               {:type m :value a :time b}
    :linearRampToValueAtTime      {:type m :value a :time b}
    :exponentialRampToValueAtTime {:type m :value a :time b}
    :setTargetAtTime              {:type m :value a :time b :tc c}
    :setValueCurveAtTime          {:type m :values (vec a) :time b :duration c}))

(defn- ramp? [e] (#{:linearRampToValueAtTime :exponentialRampToValueAtTime} (:type e)))

(defn- curve-value [{:keys [values time duration]} t]
  (let [n (count values)
        x (* (/ (dec n) duration) (- t time))
        k (long (Math/floor x))]
    (if (>= k (dec n))
      (peek values)
      (+ (nth values k) (* (- (nth values (inc k)) (nth values k)) (- x k))))))

(defn- ramp-value [{:keys [type value time]} [t0 v0] t]
  (if (= type :linearRampToValueAtTime)
    (+ v0 (* (- value v0) (/ (- t t0) (- time t0))))
    (if (or (zero? v0) (neg? (* v0 value)))
      v0
      (* v0 (Math/pow (/ value v0) (/ (- t t0) (- time t0)))))))

(defn value-at
  "The intrinsic value at time `t`, by the spec's 'Computation of Value'.
   Walks the events once carrying the function that governs the current
   interval and the anchor [time value] a following ramp starts from. A ramp
   after a setTarget starts where the setTarget starts (the spec's 'not yet
   started' case, which is the only one `write` produces)."
  [{:keys [value events]} t]
  (loop [[e & more] events
         f      (constantly value)
         anchor [##-Inf value]]
    (if (nil? e)
      (f t)
      (let [{:keys [type time]} e]
        (cond
          (ramp? e)
          (let [[t0 :as a] anchor]
            (cond (< t t0)   (f t)
                  (< t time) (ramp-value e a t)
                  :else      (recur more (constantly (:value e)) [time (:value e)])))

          (< t time) (f t)

          :else
          (case type
            :setValueAtTime (recur more (constantly (:value e)) [time (:value e)])
            :setTargetAtTime
            (let [v0 (f time)
                  {:keys [tc] target :value} e
                  g (if (zero? tc)
                      (constantly target)
                      (fn [x] (+ target (* (- v0 target) (Math/exp (- (/ (- x time) tc)))))))]
              (recur more g [time v0]))
            :setValueCurveAtTime
            (let [end (or (:hold-at e) (+ time (:duration e)))]
              (if (< t end)
                (curve-value e t)
                (let [v (curve-value e end)] (recur more (constantly v) [end v]))))))))))

(defn insert
  "Insert one call's event after every event at or before its time. Throws for
   an event that lands inside a curve, or a curve that would contain one — the
   browser's NotSupportedError."
  [tl call]
  (when-let [err (call-error call)]
    (throw (ex-info "invalid automation call" {:error err :call call})))
  (let [e (call->event call)
        inside? (fn [{:keys [type time duration hold-at]} x]
                  (and (= type :setValueCurveAtTime) (< time x (or hold-at (+ time duration)))))
        evs (:events tl)]
    (when (or (some #(inside? % (:time e)) evs)
              (and (= :setValueCurveAtTime (:type e)) (some #(inside? e (:time %)) evs)))
      (throw (ex-info "automation event overlaps a curve" {:error :overlaps-curve :call call})))
    (let [[before after] (split-with #(<= (:time %) (:time e)) evs)]
      (assoc tl :events (into (into (vec before) [e]) after)))))

(defn hold
  "cancelAndHoldAtTime(tc): the spec's algorithm. The value the timeline would
   have had at tc holds afterwards, with no event after tc left. Returns the
   timeline and the case taken, which is what an engine without
   cancelAndHoldAtTime needs to emulate it."
  [{:keys [events] :as tl} tc]
  (let [v  (value-at tl tc)
        e1 (last (filter #(<= (:time %) tc) events))
        e2 (first (filter #(> (:time %) tc) events))
        kept (filterv #(<= (:time %) tc) events)
        ;; A curve still running at tc is what tc cuts, even with a ramp after
        ;; it: that ramp starts where the curve ends, so it isn't running yet.
        ;; The spec's step order (ramp first) assumes the ramp is the active
        ;; automation; this keeps that meaning.
        curve-running? (and (= :setValueCurveAtTime (:type e1))
                            (< tc (or (:hold-at e1) (+ (:time e1) (:duration e1)))))
        ramps-at-tc (filterv #(and (ramp? %) (= (:time %) tc)) kept)
        [evs case*]
        (cond
          (and (ramp? e2) (not curve-running?))
          [(conj kept (assoc e2 :time tc :value v)) :ramp]

          (= :setTargetAtTime (:type e1))
          [(conj kept {:type :setValueAtTime :value v :time tc}) :target]

          curve-running?
          [(conj (pop kept) (assoc e1 :hold-at tc)) :curve]

          :else [kept :none])]
    {:timeline (assoc tl :events evs)
     :case case*
     :value v
     :ramp e2
     :curve (when curve-running? e1)
     :ramps-at-tc ramps-at-tc}))

(defn- hold-calls
  "The calls that make a real AudioParam match `hold`. With
   cancelAndHoldAtTime that is the call itself; without it (Firefox), the
   spec's rewrite done by hand: cancel, then re-add a ramp ending at tc when
   one was cut. Exact except for a curve cut mid-way, which the cancel removes
   whole; at the current time that only affects audio not yet rendered."
  [{:keys [case value ramp curve ramps-at-tc]} tc cancel-and-hold?]
  (if cancel-and-hold?
    [[:cancelAndHoldAtTime tc]]
    (cond
      (= case :curve)  [[:cancelScheduledValues (:time curve)]]
      (seq ramps-at-tc) (into [[:cancelScheduledValues tc]]
                              (map (fn [r] [(:type r) (:value r) tc]))
                              ramps-at-tc)
      (= case :ramp)   [[:cancelScheduledValues tc] [(:type ramp) value tc]]
      :else            [[:cancelScheduledValues tc]])))

(defn- end-of [{:keys [type time duration hold-at]}]
  (if (= type :setValueCurveAtTime) (or hold-at (+ time duration)) time))

(defn- canonical
  "The call that renders what the spec says `call` renders, given the timeline
   so far and the call after it. Two spellings are rewritten, both degenerate
   cases where Chrome's rendering departs from the spec:
   - a setTarget followed by a ramp: the ramp replaces it and starts from the
     value before it, so it is a setValueAtTime of that value. (Kept as a
     setTarget, a later cancelAndHold revives it in Chrome.)
   - an exponential ramp from 0 or across 0: it holds its start value and then
     steps, so it is a setValueAtTime at its end. (Chrome bends the next ramp
     for the rest of that render quantum.)"
  [tl [m v t :as call] next]
  (cond
    (and (= :setTargetAtTime m)
         (#{:linearRampToValueAtTime :exponentialRampToValueAtTime} (first next)))
    [:setValueAtTime (value-at tl t) t]

    (= :exponentialRampToValueAtTime m)
    (let [v0 (value-at tl (end-of (peek (:events tl))))]
      (if (or (zero? v0) (neg? (* v0 v))) [:setValueAtTime v t] call))

    :else call))

(defn write
  "Hold at `t`, pin the held value, then insert `calls` (absolute, in time
   order). Returns {:timeline tl' :calls [...]}, the calls being exactly what
   to replay on the AudioParam."
  ([tl t calls] (write tl t calls {:cancel-and-hold? true}))
  ([tl t calls {:keys [cancel-and-hold?]}]
   (when-let [err (program-error calls)]
     (throw (ex-info "invalid automation program" {:error err :calls calls})))
   (when (some #(< (call-time %) t) calls)
     (throw (ex-info "program starts before the write time" {:error :before-write :t t})))
   (let [h   (hold tl t)
         pin [:setValueAtTime (:value h) t]
         [tl' calls']
         (reduce (fn [[tl acc] [call next]]
                   (let [call (canonical tl call next)]
                     [(insert tl call) (conj acc call)]))
                 [(insert (:timeline h) pin) []]
                 (map vector calls (concat (rest calls) [nil])))]
     {:timeline tl'
      :calls (into (conj (hold-calls h t cancel-and-hold?) pin) calls')})))

(defn prune
  "Drop events that can no longer affect a value at or after `t` (the browser
   does the same as time passes). Keeps the event governing `t` and the anchor a
   following ramp needs."
  [{:keys [events] :as tl} t]
  (let [past (count (take-while #(< (:time %) t) events))
        keep-from (max 0 (- past 2))]
    (if (zero? keep-from)
      tl
      (let [v (value-at (assoc tl :events (subvec events 0 keep-from))
                        (:time (nth events keep-from)))]
        (assoc tl :value v :events (subvec events keep-from))))))

;; ---- envelopes are program templates ---------------------------------------------

(defn adsr
  "Gate-on and gate-off programs. setTargetAtTime reaches ~95 % in 3τ."
  [{:keys [attack decay sustain release peak floor] :or {peak 1 floor 0}}]
  {:on  [[:setValueAtTime floor 0]
         [:linearRampToValueAtTime peak attack]
         [:setTargetAtTime sustain attack (/ decay 3)]]
   :off [[:setTargetAtTime floor 0 (/ release 3)]]})

(defn adsr-program
  "Builds `{:on [...] :off [...]}` IDL calls from an ADSR map with `:sustain` in
   [0, 1]. With `:velocity?` in the map, `velocity` in [0, 1] sets how far from
   `:floor` towards `:peak` the envelope reaches."
  ([env] (adsr-program env 1))
  ([{:keys [attack decay sustain release floor peak velocity?]
     :or   {attack 0.01 decay 0.15 sustain 0.6 release 0.3 floor 0.0 peak 1.0}}
    velocity]
   (let [a   (max 0.001 (double attack))
         d   (max 0.001 (double decay))
         r   (max 0.001 (double release))
         s   (-> (double sustain) (max 0.0) (min 1.0))
         lo  (double floor)
         hi  (+ lo (* (if velocity? velocity 1) (- (double peak) lo)))
         sus (+ lo (* s (- hi lo)))]
     (adsr {:attack a :decay d :sustain sus :release r :peak hi :floor lo}))))
