(ns blzr.engine.reconcile
  #?(:cljs (:require [blzr.engine.runtime :as runtime])))

(defn clone-id [child-id voice-idx]
  (str child-id "#" voice-idx))

(defn- normalize-type [t]
  (when t (keyword t)))

(defn- node-index [template]
  (let [nodes (:nodes template)]
    (cond
      (map? nodes)
      (reduce-kv (fn [acc id n]
                   (let [t (normalize-type (:type n))]
                     (if (= :module t)
                       acc
                       (assoc acc id {:id id :type t :data (or (:data n) {})}))))
                 {}
                 nodes)

      (sequential? nodes)
      (reduce (fn [acc n]
                (let [t (normalize-type (:type n))]
                  (if (= :module t)
                    acc
                    (assoc acc (:id n) {:id (:id n) :type t :data (or (:data n) {})}))))
              {}
              nodes)

      :else {})))

(defn- edge-tuple [e]
  [(:source e)
   (or (:sourceHandle e) (:source-handle e))
   (:target e)
   (or (:targetHandle e) (:target-handle e))])

(defn- edge-set [template nodes-idx]
  (into #{}
        (comp (map edge-tuple)
              (filter (fn [[s _ t _]]
                        (and (contains? nodes-idx s)
                             (contains? nodes-idx t)))))
        (:edges template)))

(defn- node-spec [n]
  {:type (:type n) :data (:data n)})

(defn- param-ops [id before-data after-data per-voice shared-voices]
  (when (pos? shared-voices)
    (mapcat
     (fn [[k v]]
       (if (contains? per-voice k)
         (map (fn [voice-idx] [:set-param voice-idx id k v]) (range shared-voices))
         [[:set-shared id k v]]))
     (filter (fn [[k v]] (not= v (get before-data k))) after-data))))

(defn plan
  ([before after voices]
   (let [prev-voices (if (seq (node-index before)) voices 0)]
     (plan before after prev-voices voices)))
  ([before after prev-voices next-voices]
   (let [prev-voices   (max 0 (long (or prev-voices 0)))
         next-voices   (max 0 (long (or next-voices 0)))
         shared-voices (min prev-voices next-voices)
         a-nodes       (node-index before)
         b-nodes       (node-index after)
         a-edges       (edge-set before a-nodes)
         b-edges       (edge-set after b-nodes)
         per-voice     (set (:per-voice after))
         shared-vs     (range shared-voices)
         shrunk-vs     (range next-voices prev-voices)
         grown-vs      (range prev-voices next-voices)
         removed       (sort (remove b-nodes (keys a-nodes)))
         added         (sort (remove a-nodes (keys b-nodes)))
         common        (sort (filter b-nodes (keys a-nodes)))
         replaced      (filterv #(not= (:type (a-nodes %)) (:type (b-nodes %))) common)
         replaced-set  (set replaced)
         retained      (filterv #(= (:type (a-nodes %)) (:type (b-nodes %))) common)
         touches-repl? (fn [[s _ t _]] (or (contains? replaced-set s) (contains? replaced-set t)))
         disc-shared   (filter #(or (not (contains? b-edges %)) (touches-repl? %)) a-edges)
         conn-shared   (filter #(or (not (contains? a-edges %)) (touches-repl? %)) b-edges)
         fan           (fn [f coll vs] (for [id coll, v vs] (f id v)))
         edge-fan      (fn [op coll vs] (for [[s sh t th] coll, v vs] [op v s sh t th]))]
     (vec
      (concat
       (edge-fan :disconnect disc-shared shared-vs)
       (edge-fan :disconnect a-edges shrunk-vs)
       (fan (fn [id v] [:remove-node v id]) removed shared-vs)
       (fan (fn [id v] [:remove-node v id]) (sort (keys a-nodes)) shrunk-vs)
       (fan (fn [id v] [:replace-node v id (node-spec (b-nodes id))]) replaced shared-vs)
       (fan (fn [id v] [:create-node v id (node-spec (b-nodes id))]) added shared-vs)
       (fan (fn [id v] [:create-node v id (node-spec (b-nodes id))]) (sort (keys b-nodes)) grown-vs)
       (edge-fan :connect conn-shared shared-vs)
       (edge-fan :connect b-edges grown-vs)
       (mapcat (fn [id]
                 (param-ops id (:data (a-nodes id)) (:data (b-nodes id)) per-voice shared-voices))
               retained))))))

#?(:cljs
   (defn apply-plan!
     ([rt ops] (apply-plan! rt ops 0))
     ([rt ops voices]
      (doseq [op ops]
        (case (first op)
          :create-node  (let [[_ v id spec] op]
                          (runtime/create-node! rt {:id (clone-id id v)
                                                    :type (:type spec)
                                                    :data (:data spec)}))
          :replace-node (let [[_ v id spec] op
                              cid (clone-id id v)]
                          (runtime/destroy-node! rt cid)
                          (runtime/create-node! rt {:id cid
                                                    :type (:type spec)
                                                    :data (:data spec)}))
          :remove-node  (let [[_ v id] op]
                          (runtime/destroy-node! rt (clone-id id v)))
          :connect      (let [[_ v s sh t th] op]
                          (runtime/connect! rt {:source-id (clone-id s v)
                                                :source-handle sh
                                                :target-id (clone-id t v)
                                                :target-handle th}))
          :disconnect   (let [[_ v s sh t th] op]
                          (runtime/disconnect! rt {:source-id (clone-id s v)
                                                   :source-handle sh
                                                   :target-id (clone-id t v)
                                                   :target-handle th}))
          :set-param    (let [[_ v id pk pv] op]
                          (runtime/set-param! rt {:id (clone-id id v) :param pk :value pv}))
          :set-shared   (let [[_ id pk pv] op]
                          (if (runtime/has-node? rt id)
                            (runtime/set-param! rt {:id id :param pk :value pv})
                            (dotimes [v voices]
                              (runtime/set-param! rt {:id (clone-id id v) :param pk :value pv}))))
          nil)))))
