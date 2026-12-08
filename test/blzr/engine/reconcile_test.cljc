(ns blzr.engine.reconcile-test
  (:require
   [blzr.engine.reconcile :as reconcile]
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check :as tc]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]))

(def ^:private op-rank
  {:disconnect   0
   :remove-node  1
   :replace-node 2
   :create-node  3
   :connect      4
   :set-param    5
   :set-shared   5})

(defn- base-template []
  {:nodes [{:id "osc" :type :osc :data {:frequency 440 :type "sawtooth"}}
           {:id "flt" :type :flt :data {:frequency 1200 :Q 1.0}}
           {:id "amp" :type :amp :data {:gain 0.5}}]
   :edges [{:source "osc" :sourceHandle "audio-out" :target "flt" :targetHandle "audio-in"}
           {:source "flt" :sourceHandle "audio-out" :target "amp" :targetHandle "audio-in"}]
   :per-voice #{:frequency}})

(deftest fresh-mount-creates-before-connects-for-all-voices
  (let [ops (reconcile/plan nil (base-template) 4)
        creates (filter #(= :create-node (first %)) ops)
        connects (filter #(= :connect (first %)) ops)]
    (is (= 12 (count creates)))
    (is (= 8 (count connects)))
    (is (apply <= (map (comp op-rank first) ops)))
    (is (= #{"osc#0" "osc#1" "osc#2" "osc#3"}
           (set (map #(reconcile/clone-id (nth % 2) (nth % 1))
                     (filter #(= "osc" (nth % 2)) creates)))))))

(deftest map-and-vector-node-templates-produce-identical-plans
  (let [vec-tpl (base-template)
        map-tpl (assoc vec-tpl :nodes {"osc" {:type :osc :data {:frequency 440 :type "sawtooth"}}
                                       "flt" {:type :flt :data {:frequency 1200 :Q 1.0}}
                                       "amp" {:type :amp :data {:gain 0.5}}
                                       "mod" {:type :module :data {}}})]
    (is (= (reconcile/plan nil vec-tpl 3)
           (reconcile/plan nil map-tpl 3)))))

(deftest identical-templates-emit-no-ops
  (let [tpl (base-template)]
    (is (= [] (reconcile/plan tpl tpl 4)))))

(deftest value-only-change-emits-only-param-ops
  (let [before (base-template)
        after (-> before
                  (assoc-in [:nodes 0 :data :frequency] 880)
                  (assoc-in [:nodes 1 :data :Q] 4.0))
        ops (reconcile/plan before after 3)]
    (is (= [[:set-shared "flt" :Q 4.0]
            [:set-param 0 "osc" :frequency 880]
            [:set-param 1 "osc" :frequency 880]
            [:set-param 2 "osc" :frequency 880]]
           ops))))

(deftest type-change-replaces-node-and-rewires-incident-edges
  (let [before (base-template)
        after (assoc-in before [:nodes 1 :type] :dly)
        ops (reconcile/plan before after 2)
        by-op (group-by first ops)]
    (is (= 4 (count (:disconnect by-op))))
    (is (= 2 (count (:replace-node by-op))))
    (is (= 4 (count (:connect by-op))))
    (is (apply <= (map (comp op-rank first) ops)))))

(deftest resizing-voice-count-only-touches-delta-voices
  (let [tpl (base-template)
        grown (reconcile/plan tpl tpl 2 4)
        shrunk (reconcile/plan tpl tpl 4 2)]
    (is (= #{2 3} (set (map second grown))))
    (is (= #{:create-node :connect} (set (map first grown))))
    (is (= #{2 3} (set (map second shrunk))))
    (is (= #{:disconnect :remove-node} (set (map first shrunk))))))

(def ^:private node-id-gen (gen/elements ["a" "b" "c" "d"]))
(def ^:private node-type-gen (gen/elements [:osc :flt :amp :dly]))

(def ^:private template-gen
  (gen/let [ids (gen/fmap distinct (gen/vector node-id-gen 0 4))
            types (gen/vector node-type-gen (count ids))
            vals (gen/vector (gen/choose 1 10) (count ids))
            raw-edges (gen/vector (gen/tuple node-id-gen node-id-gen) 0 4)]
    {:nodes (mapv (fn [id t v] {:id id :type t :data {:gain v}}) ids types vals)
     :edges (mapv (fn [[s t]] {:source s :sourceHandle "audio-out" :target t :targetHandle "audio-in"}) raw-edges)
     :per-voice #{}}))

(deftest plan-always-preserves-op-ordering-and-idempotence
  (let [result (tc/quick-check
                100
                (prop/for-all [before template-gen
                               after template-gen
                               v1 (gen/choose 0 4)
                               v2 (gen/choose 0 4)]
                  (let [ops (reconcile/plan before after v1 v2)
                        ranks (map (comp op-rank first) ops)]
                    (and (or (empty? ranks) (apply <= ranks))
                         (empty? (reconcile/plan after after v2 v2))))))]
    (is (:pass? result) (pr-str result))))
