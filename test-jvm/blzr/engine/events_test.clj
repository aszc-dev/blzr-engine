(ns blzr.engine.events-test
  (:require [clojure.test :refer [deftest is testing]]
            [blzr.engine.catalog :as catalog]
            [blzr.engine.events :as events]))

(deftest gate-handle-roundtrip
  (is (= :gain.gate (events/gate-handle :gain)))
  (is (= :gain (events/parse-gate-handle :gain.gate)))
  (is (= :frequency (events/parse-gate-handle "frequency.gate")))
  (is (nil? (events/parse-gate-handle :gain)))
  (is (nil? (events/parse-gate-handle ".gate")))
  (is (nil? (events/parse-gate-handle nil))))

(deftest event-compatibility-is-strict
  (is (true? (events/compatible? :gate :gate)))
  (is (true? (events/compatible? :gate :trigger)))
  (is (true? (events/compatible? :trigger :trigger)))
  (is (false? (events/compatible? :trigger :gate)))
  (is (false? (events/compatible? :cv :gate)))
  (is (false? (events/compatible? :audio :trigger))))

(deftest catalog-exposes-static-and-dynamic-event-ports
  (testing "sampler declares static :trig event input"
    (let [sampler (catalog/node :sampler)
          rows    (catalog/event-rows sampler {})
          geom    (catalog/geometry sampler {})]
      (is (= :trigger (events/event-input-kind sampler :trig)))
      (is (= [:trig] (mapv :id rows)))
      (is (some #(and (= :trig (:id %))
                      (= :event (:signal %))
                      (= :trigger (:event-kind %)))
                geom))))

  (testing "midi declares dual-mode :gate output"
    (let [midi (catalog/node :midi)
          geom (catalog/geometry midi {})]
      (is (= :gate (events/event-output-kind midi :gate)))
      (is (some #(and (= :gate (:id %))
                      (= :gate (:event-kind %)))
                geom))))

  (testing "clock exposes :hz and dual-mode :trig gate output"
    (let [clock (catalog/node :clock)
          rows  (catalog/output-rows clock {})
          geom  (catalog/geometry clock {})]
      (is (= :gate (events/event-output-kind clock :trig)))
      (is (= [:hz :trig] (mapv :id rows)))
      (is (some #(and (= :trig (:id %))
                      (= :right (:side %))
                      (= :gate (:event-kind %)))
                geom))))

  (testing "active ADSR automation creates dynamic :param.gate handle"
    (let [amp  (catalog/node :amp)
          env  {:attack 0.01 :decay 0.1 :sustain 0.6 :release 0.2 :floor 0.0 :peak 1.0}
          rows (catalog/event-rows amp {:automations {:gain env}})
          geom (catalog/geometry amp {:automations {:gain env}})]
      (is (empty? (catalog/event-rows amp {})))
      (is (= [:gain.gate] (mapv :id rows)))
      (is (some #(and (= :gain.gate (:id %))
                      (= :event (:signal %))
                      (= :gate (:event-kind %)))
                geom)))))

(deftest route-event-dispatches-sampler-and-adsr
  (let [env   {:attack 0.05 :decay 0.2 :sustain 0.5 :release 0.3 :floor 0.0 :peak 1.0}
        edges #{{:source-id "m1" :source-handle "gate" :target-id "s1" :target-handle "trig"}
                {:source-id "m1" :source-handle "gate" :target-id "a1" :target-handle "gain.gate"}
                {:source-id "m1" :source-handle "gate" :target-id "a2" :target-handle "gain"}}
        types {"m1" :midi "s1" :sampler "a1" :amp "a2" :amp}
        data  {"a1" {:automations {:gain env}}
               "a2" {:automations {:gain env}}}]
    (testing "gate-on triggers sampler and ADSR gate, ignores CV edge"
      (let [actions (events/route-event edges catalog/node-specs types data
                                        {:source-id "m1" :source-handle :gate :kind :gate-on :at 1.5 :velocity 0.8})]
        (is (= #{{:action :play-sample :id "s1" :at 1.5}
                 {:action :trigger-param :id "a1" :param :gain :env env :at 1.5 :velocity 0.8}}
               (set actions)))))

    (testing "gate-off releases ADSR gate only, does not retrigger sampler"
      (let [actions (events/route-event edges catalog/node-specs types data
                                        {:source-id "m1" :source-handle :gate :kind :gate-off :at 2.0})]
        (is (= [{:action :release-param :id "a1" :param :gain :env env :at 2.0}]
               actions))))))
