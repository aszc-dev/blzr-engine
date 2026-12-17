(ns blzr.engine.voice.allocation-test
  (:require
   [blzr.engine.voice.allocation :as allocation]
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check :as tc]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]))

(def poly {:voicing/mode :poly :voicing/steal :oldest})

;; ── examples (ported from the pre-extraction available-voice unit tests) ──

(deftest picks-a-free-slot-first
  (let [[id _] (allocation/allocate poly {} ["n1" "n2"] 60 0)]
    (is (= "n1" id))))

(deftest skips-active-slots
  (let [state {"n1" {:note 50 :active? true :ts 100}}
        [id _] (allocation/allocate poly state ["n1" "n2"] 60 200)]
    (is (= "n2" id))))

(deftest steals-oldest-when-all-active
  (let [state {"n1" {:note 50 :active? true :ts 200}
               "n2" {:note 51 :active? true :ts 100}}
        [id _] (allocation/allocate poly state ["n1" "n2"] 60 300)]
    (is (= "n2" id))))

(deftest same-note-retrigger-returns-already-active-voice
  (let [state {"n1" {:note 60 :active? true :ts 100}
               "n2" {:note 61 :active? true :ts 50}}
        [id new-state] (allocation/allocate poly state ["n1" "n2"] 60 200)]
    (is (= "n1" id) "retriggers the voice already sounding that note, not a steal")
    (is (= 200 (get-in new-state ["n1" :ts])) "retrigger still updates the timestamp")))

(deftest free-slot-chosen-before-any-steal
  (let [state {"n1" {:note 50 :active? true :ts 999}}
        [id _] (allocation/allocate poly state ["n1" "n2"] 60 0)]
    (is (= "n2" id) "n2 is free — must not steal n1 even though n1 looks stealable")))

(deftest mono-mode-always-returns-the-single-first-voice
  (let [mono {:voicing/mode :mono}
        [id1 s1] (allocation/allocate mono {} ["n1" "n2" "n3"] 60 0)
        [id2 _s2] (allocation/allocate mono s1 ["n1" "n2" "n3"] 64 10)]
    (is (= "n1" id1))
    (is (= "n1" id2) "mono ignores voice-ids beyond the first — always retriggers n1")))

(deftest steal-policy-lowest-highest-empty-voice-ids-does-not-throw
  (testing "misconfigured zero-voice instrument must not crash allocate"
    (let [[id-lo _] (allocation/allocate (assoc poly :voicing/steal :lowest) {} [] 60 0)
          [id-hi _] (allocation/allocate (assoc poly :voicing/steal :highest) {} [] 60 0)]
      (is (nil? id-lo))
      (is (nil? id-hi)))))

(deftest release-marks-all-voices-playing-note-inactive
  (let [state {"v1" {:note 60 :active? true :ts 1}
               "v2" {:note 60 :active? true :ts 2}
               "v3" {:note 64 :active? true :ts 3}}
        [released new-state] (allocation/release state 60)]
    (is (= #{"v1" "v2"} (set released)))
    (is (false? (get-in new-state ["v1" :active?])))
    (is (false? (get-in new-state ["v2" :active?])))
    (is (true? (get-in new-state ["v3" :active?])))))

;; ── properties ──────────────────────────────────────────────────────────

(def voice-ids-gen
  (gen/let [n (gen/choose 1 8)] (mapv #(str "v" %) (range n))))

(def notes-gen (gen/vector (gen/choose 21 108) 0 40))

(def prop-capacity-respected
  (prop/for-all [voice-ids voice-ids-gen
                 notes notes-gen]
    (let [final (reduce (fn [st [i note]]
                          (second (allocation/allocate poly st voice-ids note i)))
                        {} (map-indexed vector notes))
          active (filter (comp :active? val) final)]
      (<= (count active) (count voice-ids)))))

(deftest capacity-respected
  (let [result (tc/quick-check 200 prop-capacity-respected)]
    (is (:pass? result) (pr-str result))))

(def prop-oldest-steal-honoured
  (prop/for-all [voice-ids voice-ids-gen]
    ;; fill every slot with a distinct note, ascending timestamps, then one
    ;; more note (guaranteed new, out of range) must steal the min-ts slot.
    (let [filled (reduce (fn [st [i vid]] (assoc st vid {:note (+ 1000 i) :active? true :ts i}))
                         {} (map-indexed vector voice-ids))
          oldest-id (first voice-ids)
          [chosen _] (allocation/allocate poly filled voice-ids 9999 (count voice-ids))]
      (= chosen oldest-id))))

(deftest oldest-steal-honoured
  (let [result (tc/quick-check 100 prop-oldest-steal-honoured)]
    (is (:pass? result) (pr-str result))))

(def prop-release-invariant
  (prop/for-all [voice-ids voice-ids-gen
                 notes notes-gen]
    (let [final (reduce (fn [st [i note]]
                          (second (allocation/allocate poly st voice-ids note i)))
                        {} (map-indexed vector notes))
          note (or (first notes) 60)
          [_ released-state] (allocation/release final note)
          active (filter (comp :active? val) released-state)]
      (not-any? #(= note (:note (val %))) active))))

(deftest release-invariant
  (let [result (tc/quick-check 200 prop-release-invariant)]
    (is (:pass? result) (pr-str result))))

(def prop-alternating-allocate-release-round-trips
  (prop/for-all [voice-ids voice-ids-gen
                 note (gen/choose 21 108)
                 n (gen/choose 1 10)]
    (let [final (reduce (fn [st i]
                          (let [[_ s1] (allocation/allocate poly st voice-ids note i)
                                [_ s2] (allocation/release s1 note)]
                            s2))
                        {} (range n))
          active-for-note (filter #(and (:active? (val %)) (= note (:note (val %)))) final)]
      (<= (count active-for-note) 1))))

(deftest alternating-allocate-release-round-trips
  (let [result (tc/quick-check 200 prop-alternating-allocate-release-round-trips)]
    (is (:pass? result) (pr-str result))))

;; ── legato ──────────────────────────────────────────────────────────────

(def legato {:voicing/legato? true})

(deftest legato-ties-only-a-note-that-overlaps-the-single-voice
  (let [[_ s1 first-tied?] (allocation/allocate legato {} ["v"] 60 0)
        [_ s2 tied?]       (allocation/allocate legato s1 ["v"] 64 1)]
    (is (false? first-tied?))
    (is (true? tied?))
    (is (= [[] "v"] (let [[released _ [resumed]] (allocation/release s2 64)] [released resumed])))
    (is (false? (last (allocation/allocate {} s1 ["v"] 64 1))) "off by default")
    (is (false? (last (allocation/allocate legato {"v" {:note 60 :active? true :ts 0}
                                                   "w" {:note 62 :active? true :ts 1}}
                                           ["v" "w"] 64 2)))
        "a stolen voice of a pool retriggers")))

(def key-events-gen
  (gen/vector (gen/tuple (gen/elements [:on :off]) (gen/choose 60 64)) 0 40))

(def prop-legato-sounds-the-latest-held-key
  (prop/for-all [events key-events-gen]
    (loop [state {} held [] [[kind note] & more] events]
      (if-not kind
        true
        (let [others (filterv #(not= note %) held)]
          (if (= :on kind)
            (let [[_ state' tied?] (allocation/allocate legato state ["v"] note 0)]
              (and (= tied? (boolean (seq held)))
                   (= note (get-in state' ["v" :note]))
                   (recur state' (conj others note) more)))
            (let [[released state' resumed] (allocation/release state note)]
              (and (= (seq released) (when (= held [note]) ["v"]))
                   (= (seq resumed) (when (and (seq others) (= note (peek held))) ["v"]))
                   (= (boolean (seq others)) (boolean (get-in state' ["v" :active?])))
                   (or (empty? others) (= (peek others) (get-in state' ["v" :note])))
                   (recur state' others more)))))))))

(deftest legato-sounds-the-latest-held-key
  (let [result (tc/quick-check 500 prop-legato-sounds-the-latest-held-key)]
    (is (:pass? result) (pr-str result))))

(def unison {:voicing/mode :unison})
(def unison-legato {:voicing/mode :unison :voicing/legato? true})

(deftest unison-allocates-every-voice-to-the-same-note
  (let [[ids1 s1 tied1?] (allocation/allocate-voices unison {} ["v0" "v1" "v2"] 60 10)
        [ids2 s2 tied2?] (allocation/allocate-voices unison s1 ["v0" "v1" "v2"] 64 20)
        [released s3 resumed] (allocation/release s2 64)]
    (is (= ["v0" "v1" "v2"] ids1))
    (is (false? tied1?))
    (is (= ["v0" "v1" "v2"] ids2))
    (is (false? tied2?))
    (is (= #{"v0" "v1" "v2"} (set released)))
    (is (empty? resumed))
    (is (every? #(false? (get-in s3 [% :active?])) ["v0" "v1" "v2"]))))

(deftest unison-legato-ties-and-resumes-all-voices
  (let [[ids1 s1 tied1?] (allocation/allocate-voices unison-legato {} ["v0" "v1"] 60 10)
        [ids2 s2 tied2?] (allocation/allocate-voices unison-legato s1 ["v0" "v1"] 64 20)
        [rel1 s3 res1]   (allocation/release s2 64)
        [rel2 s4 res2]   (allocation/release s3 60)]
    (is (= ["v0" "v1"] ids1 ids2))
    (is (false? tied1?))
    (is (true? tied2?))
    (is (empty? rel1))
    (is (= #{"v0" "v1"} (set res1)))
    (is (every? #(= 60 (get-in s3 [% :note])) ["v0" "v1"]))
    (is (= #{"v0" "v1"} (set rel2)))
    (is (empty? res2))
    (is (every? #(false? (get-in s4 [% :active?])) ["v0" "v1"]))))

(deftest unison-legato-retriggers-when-some-voices-are-silent
  (let [state         {"v0" {:note 60 :active? true :ts 1}}
        [ids _ tied?] (allocation/allocate-voices unison-legato state ["v0" "v1"] 64 2)]
    (is (= ["v0" "v1"] ids))
    (is (false? tied?))))

(deftest unison-detune-spreads-symmetrically
  (is (= [-6.0 -3.0 0.0 3.0 6.0]
         (mapv #(allocation/unison-detune-cents 12 % 5) (range 5))))
  (is (= 0.0 (allocation/unison-detune-cents 0 2 5)))
  (is (= 0.0 (allocation/unison-detune-cents 12 0 1))))
