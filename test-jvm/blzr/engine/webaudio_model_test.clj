(ns blzr.engine.webaudio-model-test
  "The generated model (bb webaudio:extract) is complete enough to derive nodes
   from: a regression in the extractor shows up here as a hole, not as a node
   that silently lost a control."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]))

(def model (edn/read-string (slurp (io/resource "blzr/engine/webaudio.edn"))))

(deftest every-node-states-its-io-and-every-member-its-doc
  (doseq [[iface {:keys [io members]}] (:nodes model)]
    (testing iface
      (is (every? #(contains? io %) [:noi :noo :tail-time]))
      ;; channel config is about inputs; the spec's no-input table omits it
      (when-not (= 0 (:noi io))
        (is (every? #(contains? io %) [:cc :cc-mode :cc-interp])))
      (is (seq members))
      (is (every? :doc members) (pr-str (remove :doc members))))))

(deftest every-audio-param-carries-its-table
  (let [params (for [[iface {:keys [members]}] (:nodes model)
                     m members :when (= :param (:widget m))]
                 (assoc m :iface iface))]
    (is (= 24 (count params)))
    (doseq [p params]
      (is (every? #(contains? p %) [:default :min :max :rate]) (pr-str (select-keys p [:iface :name]))))))

(deftest the-automation-vocabulary-names-its-time-arguments
  (let [methods (filter #(= :method (:kind %)) (get-in model [:audio-param :members]))]
    (is (= #{:setValueAtTime :linearRampToValueAtTime :exponentialRampToValueAtTime :setTargetAtTime
             :setValueCurveAtTime :cancelScheduledValues :cancelAndHoldAtTime}
           (set (map :name methods))))
    (doseq [m methods]
      (is (= 1 (count (filter #(re-find #"Time$" (name (:name %))) (:args m)))) (pr-str (:name m))))))
