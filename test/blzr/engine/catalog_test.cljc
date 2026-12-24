(ns blzr.engine.catalog-test
  (:require [blzr.engine.catalog :as catalog]
            [blzr.engine.midi.controllers :as controllers]
            [clojure.test :refer [deftest is testing]]))

(deftest catalog-covers-every-engine-node-and-spec-era-additions
  (let [expected #{:osc :const :noise :sampler :in :media
                   :flt :amp :dly :dist :reverb :comp :panner :pan3d :iir
                   :lfo :fm-op :supersaw :comb :wavefold
                   :mul :add :env :granular :ladder :svf :svf-hplp :korg35 :hold :slew :cmp :vco :adsr :mux :split :merge :scope
                   :midi :midi-cc :clock :out :stream-out}]
    (is (= expected (set (keys catalog/nodes))))))

(deftest every-catalog-node-is-well-formed
  (let [valid-cats (set catalog/category-order)]
    (doseq [[k n] catalog/nodes]
      (testing (name k)
        (is (= k (:key n)))
        (is (string? (:name n)))
        (is (= (:name n) (:label n)))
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
    (is (= {:label "IR" :type :enum :default "room"
            :options ["hall" "room" "plate" "spring"]}
           reverb-ir))
    (is (= {:label "Curve" :type :enum :default "soft"
            :options ["soft" "hard" "fuzz" "clean" "soft-limit"]}
           dist-curve))))

(deftest no-shipped-node-leaves-unbounded-ui-range
  (is (= [] (catalog/needs-ui-range catalog/nodes))))

(deftest every-face-label-is-short-and-human
  (doseq [[k n] catalog/nodes
          member (catalog/face n)
          :let [label (or (:label member) (name (:name member)))]]
    (testing (str (name k) "/" (name (:name member)) " (" label ")")
      (is (<= (count label) 9))
      (is (nil? (re-find #"[a-z][A-Z]" (clojure.string/replace label "dB" "")))))))

(deftest every-face-fits-its-node-with-params-first
  (doseq [[k n] catalog/nodes]
    (testing (name k)
      (let [rows (catalog/face n)
            visual-r (get-in n [:visual :rows] 0)
            param-flags (map #(= :param (:widget %)) rows)]
        (is (<= (+ (count rows) visual-r) (catalog/face-rows n)))
        (is (= param-flags (concat (filter true? param-flags) (filter false? param-flags)))
            "all :param rows must precede non-param rows")))))

(deftest every-param-has-one-left-handle-at-its-face-row
  (doseq [[k n] catalog/nodes]
    (testing (name k)
      (let [rows (catalog/face n)
            param-members (filterv #(= :param (:widget %)) (:members n))
            left-handles (:left (catalog/handles n))
            left-geom (filterv #(and (= :left (:side %)) (= :cv (:signal %))) (catalog/geometry n))]
        (is (= (count param-members) (count left-handles) (count left-geom)))
        (doseq [[[row m] g] (map vector left-handles left-geom)]
          (is (= m (nth rows row)))
          (is (= (:name m) (:id g)))
          (is (= 0.0 (:x g)))
          (is (= (+ catalog/header-height (* row catalog/row-height) (/ catalog/row-height 2.0))
                 (:y g))))))))

(deftest no-two-handles-on-a-rail-violate-the-pitch-rule
  (let [check-rail (fn [hs coord-k expected-pitch]
                     (let [coords (sort (map coord-k hs))]
                       (doseq [[a b] (partition 2 1 coords)]
                         (is (>= (- b a) (- expected-pitch 1e-9))))
                       (doseq [h hs]
                         (is (<= (:hit-size h) (+ expected-pitch 1e-9))))))]
    (doseq [[k n] catalog/nodes]
      (testing (name k)
        (let [geom (catalog/geometry n)
              by-side (group-by :side geom)]
          (doseq [side [:top :bottom]
                  :let [hs (get by-side side)]
                  :when (> (count hs) 1)]
            (check-rail hs :x (/ (double catalog/cell-size) (inc (count hs)))))
          (doseq [side [:left :right]
                  :let [hs (get by-side side)]
                  :when (> (count hs) 1)]
            (check-rail hs :y (double catalog/row-height))))))))

(deftest dynamic-rail-counts-and-bank-collapse
  (let [split (catalog/node :split)
        h2    (catalog/handles split)
        h8    (catalog/handles split {:numberOfOutputs 8})
        g16   (filterv #(= :bottom (:side %)) (catalog/geometry split {:numberOfOutputs 16}))
        g32   (filterv #(= :bottom (:side %)) (catalog/geometry split {:numberOfOutputs 32}))]
    (is (= [:left :right] (:bottom h2)))
    (is (= 8 (count (:bottom h8))))
    (is (= 16 (count g16)))
    (is (every? #(<= (:hit-size %) (/ (double catalog/cell-size) 17.0)) g16))
    (is (= 1 (count g32)))
    (is (true? (:bank? (first g32))))
    (is (= 32 (:count (first g32))))))

(deftest node-specs-projects-every-non-out-catalog-node
  (let [specs catalog/node-specs]
    (is (not (contains? specs :out)))
    (is (= (disj (set (keys catalog/nodes)) :out) (set (keys specs))))
    (doseq [[k n] catalog/nodes
            :when (not= k :out)
            :let [derived (get specs k)]]
      (testing (name k)
        (is (= (:name n) (:name derived)))
        (is (= (:inputs n) (:inputs derived)))
        (is (= (:outputs n) (:outputs derived)))
        (is (= (set (keys (:params n))) (set (keys (:params derived)))))))))

(deftest every-setting-is-on-the-face
  (doseq [[k n] catalog/nodes]
    (is (empty? (catalog/inside n)) (name k))))

(deftest a-node-of-two-cells-is-twice-as-tall
  (let [pan3d (catalog/node :pan3d)
        rows  (catalog/face pan3d)]
    (is (= 10 (catalog/face-rows (catalog/node :amp))))
    (is (= 22 (catalog/face-rows pan3d)))
    (is (= [384.0] (map :y (filter #(= :bottom (:side %)) (catalog/geometry pan3d)))))
    (is (= 6 (count (filter #(= :param (:widget %)) rows))))
    (is (= [:panningModel :distanceModel :refDistance :rolloffFactor
            :maxDistance :coneInnerAngle :coneOuterAngle :coneOuterGain]
           (mapv :name (drop 6 rows))))))

#?(:clj
   (deftest face-overflow-and-custom-order-on-panner-and-validation
     (let [model  (catalog/read-webaudio-model)
           bare   (catalog/derive-catalog model
                                          {:amp {:interface "GainNode" :name "Gain"
                                                 :category :effect :capability "Gain"}}
                                          {})
           pan3d  (catalog/derive-node model :pan3d
                                       {:interface "PannerNode" :name "3D Panner"
                                        :category :effect :capability "3D spatialization"
                                        :face [:coneInnerAngle :panningModel]})
           rows   (catalog/face pan3d)
           hidden (catalog/inside pan3d)]
       (is (= [[:amp :gain]] (catalog/needs-ui-range bare)))
       (is (= 10 (count rows)))
       (is (= 6 (count (filter #(= :param (:widget %)) rows))))
       (is (= :coneInnerAngle (:name (nth rows 6))))
       (is (= :panningModel (:name (nth rows 7))))
       (is (seq hidden))
       (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown Web Audio interface"
                             (catalog/derive-node model :bad {:interface "NopeNode" :name "Bad"
                                                              :category :effect :capability ""}))))))

(deftest midi-output-rows-align-right-handles-and-resolve-labels
  (let [midi     (catalog/node :midi)
        midi-out (catalog/output-rows midi {})
        midi-rh  (filterv #(= :right (:side %)) (catalog/geometry midi {}))
        offset   (count (catalog/face midi))]
    (is (= [{:id :pitch :label "Pitch"}
            {:id :gate :label "Gate" :event-kind :gate}
            {:id :velocity :label "Velocity"}
            {:id :pitch-bend :label "Bend"}
            {:id :aftertouch :label "Aftertouch"}
            {:id :voct :label "V/Oct"}
            {:id :trig :label "Trig"}
            {:id :mod-wheel :label "Mod Wheel"}]
           midi-out))
    (is (= (mapv #(+ offset %) (range 8)) (mapv :row midi-rh)))
    (is (every? #(< (:y %) (catalog/node-height midi)) midi-rh) "every output sits on the node")
    (is (= (mapv :id midi-out) (mapv :id midi-rh))))
  (let [cc (catalog/node :midi-cc)]
    (is (= [{:id :value :label "Mod Wheel"}] (catalog/output-rows cc {})))
    (is (= [{:id :value :label "Cutoff"}] (catalog/output-rows cc {:cc 74})))
    (is (= [{:id :value :label "CC 20"}] (catalog/output-rows cc {:cc 20})))
    (is (= [(count (catalog/face cc))]
           (mapv :row (filterv #(= :right (:side %)) (catalog/geometry cc {:cc 74})))))))

(deftest decibel-resonance-and-sub-millisecond-triggers-are-in-range
  (is (= -24 (get-in catalog/nodes [:flt :params :Q :min])))
  (is (= 0 (get-in catalog/nodes [:cmp :params :length :min]))))

(deftest lookup-helpers-resolve-and-fall-back
  (is (= :source (catalog/node-category :osc)))
  (is (= :output (catalog/node-category :out)))
  (is (= :routing (catalog/node-category :nonexistent)))
  (is (= "Oscillator" (catalog/node-name :osc)))
  (is (= "unknown" (catalog/node-name :unknown))))

(deftest a-midi-cc-node-has-an-output-per-controller
  (let [cc   (catalog/node :midi-cc)
        data {:cc 1 :controls [{:handle :value-2 :cc 74} {:handle :value-5 :cc 21}]}]
    (is (= [[:value "Mod Wheel"] [:value-2 "Cutoff"] [:value-5 "CC 21"]]
           (map (juxt :id :label) (catalog/output-rows cc data))))
    (is (= [:value :value-2 :value-5]
           (keep #(when (= :right (:side %)) (:id %)) (catalog/geometry cc data))))
    (is (catalog/cv-output? cc "value-2"))
    (is (not (catalog/cv-output? cc "result")))
    (is (not (catalog/cv-output? (catalog/node :osc) "value-2")))
    (is (= :value-6 (:handle (peek (controllers/add data {:cc 7})))))))
