(ns blzr.engine.catalog-test
  (:require [blzr.engine.catalog :as catalog]
            [blzr.engine.specs :as specs]
            [clojure.test :refer [deftest is testing]]))

(deftest catalog-covers-every-engine-node-and-out
  (let [expected (conj (set (keys specs/node-specs)) :out)]
    (is (= expected (set (keys catalog/nodes))))))

(deftest every-catalog-node-is-well-formed
  (let [valid-cats (set catalog/category-order)]
    (doseq [[k n] catalog/nodes]
      (testing (name k)
        (is (= k (:key n)))
        (is (string? (:name n)))
        (is (contains? valid-cats (:category n)))
        (is (string? (:capability n)))
        (is (vector? (:inputs n)))
        (is (vector? (:outputs n)))
        (is (vector? (:members n)))
        (is (map? (:params n)))
        (when (:interface n)
          (is (map? (:io n)))
          (is (set? (:support n)))
          (is (every? :doc (:members n))))))))

(deftest bcd-filter-drops-unshipped-ed-only-members
  (let [comp-names (set (map :name (get-in catalog/nodes [:comp :members])))]
    (is (contains? comp-names :threshold))
    (is (not (contains? comp-names :makeupGain)))))

(deftest spec-facts-flow-without-duplication
  (let [comp-params (get-in catalog/nodes [:comp :params])
        panner-pan  (get-in catalog/nodes [:panner :params :pan])
        flt-type    (get-in catalog/nodes [:flt :params :type])
        amp-gain    (first (filter #(= :gain (:name %)) (get-in catalog/nodes [:amp :members])))]
    (is (= {:label "Thresh" :type :audio-param :default -24 :min -100 :max 0} (:threshold comp-params)))
    (is (= {:label "Pan" :type :audio-param :default 0 :min -1 :max 1} panner-pan))
    (is (= ["lowpass" "highpass" "bandpass" "lowshelf" "highshelf" "peaking" "notch" "allpass"]
           (:options flt-type)))
    (is (= 0 (:min amp-gain)))
    (is (= 10 (:max amp-gain)))
    (is (< (:spec-min amp-gain) -1e38))
    (is (> (:spec-max amp-gain) 1e38))))

(deftest aliased-object-presets-project-to-params
  (let [reverb-ir (get-in catalog/nodes [:reverb :params :ir])
        dist-curve (get-in catalog/nodes [:dist :params :curve])]
    (is (= {:label "Impulse Response" :type :enum :default "room"
            :options ["hall" "room" "plate" "spring"]}
           reverb-ir))
    (is (= {:label "Curve" :type :enum :default "soft"
            :options ["soft" "hard" "fuzz" "clean"]}
           dist-curve))))

(deftest no-shipped-node-leaves-unbounded-ui-range
  (is (= [] (catalog/needs-ui-range catalog/nodes))))

#?(:clj
   (deftest needs-ui-range-flags-unbounded-params-and-unknown-interface-throws
     (let [model (catalog/read-webaudio-model)
           bare  (catalog/derive-catalog model
                                         {:amp {:interface "GainNode" :name "Gain"
                                                :category :effect :capability "Gain"}}
                                         {})]
       (is (= [[:amp :gain]] (catalog/needs-ui-range bare)))
       (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown Web Audio interface"
                             (catalog/derive-node model :bad {:interface "NopeNode" :name "Bad"
                                                              :category :effect :capability ""}))))))

(deftest lookup-helpers-resolve-and-fall-back
  (is (= :source (catalog/node-category :osc)))
  (is (= :output (catalog/node-category :out)))
  (is (= :routing (catalog/node-category :nonexistent)))
  (is (= "Oscillator" (catalog/node-name :osc)))
  (is (= "unknown" (catalog/node-name :unknown))))
