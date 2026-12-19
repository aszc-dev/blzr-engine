(ns blzr.engine.automation-test
  "The pure timeline against itself on both lanes, and against the browser's
   own AudioParam in the Karma lane: random programs rendered on an
   OfflineAudioContext must match `value-at`, and the rules must reject exactly
   what the browser throws for."
  (:require [blzr.engine.automation :as a]
            #?(:clj [clojure.edn :as edn])
            #?(:clj [clojure.java.io :as io])
            [clojure.test :refer [deftest is #?(:cljs async)]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; ---- generators ------------------------------------------------------------------

(defn- dbl [lo hi] (gen/double* {:min lo :max hi :NaN? false :infinite? false}))

(def gen-step
  "One event as [call-fn advance]: the call at relative time t, and how far
   the next event must start after it (a curve owns its whole duration)."
  (gen/one-of
   [(gen/fmap (fn [[v d]] [#(vector :setValueAtTime v %) d]) (gen/tuple (dbl -2 2) (dbl 0.005 0.15)))
    (gen/fmap (fn [[v d]] [#(vector :linearRampToValueAtTime v %) d]) (gen/tuple (dbl -2 2) (dbl 0.005 0.15)))
    (gen/fmap (fn [[v d]] [#(vector :exponentialRampToValueAtTime v %) d])
              (gen/tuple (gen/fmap (fn [[m s]] (* m s)) (gen/tuple (dbl 0.01 2) (gen/elements [-1 1])))
                         (dbl 0.005 0.15)))
    (gen/fmap (fn [[v k d]] [#(vector :setTargetAtTime v % k) d]) (gen/tuple (dbl -2 2) (dbl 0.005 0.1) (dbl 0.005 0.15)))
    (gen/fmap (fn [[vs dur d]] [#(vector :setValueCurveAtTime vs % dur) (+ dur d)])
              (gen/tuple (gen/vector (dbl -2 2) 2 6) (dbl 0.01 0.1) (dbl 0.005 0.1)))]))

(def gen-program
  "A canonical relative program: events in time order, the first after 0."
  (gen/fmap (fn [[first-gap steps]]
              (first (reduce (fn [[calls t] [f adv]] [(conj calls (f t)) (+ t adv)])
                             [[] first-gap] steps)))
            (gen/tuple (dbl 0.001 0.05) (gen/vector gen-step 1 6))))

(def gen-case
  "A gate on at t1 and a gate off at t2 over a random intrinsic value."
  (gen/fmap (fn [[v0 on off t1 dt]] {:v0 v0 :on on :off off :t1 t1 :t2 (+ t1 dt)})
            (gen/tuple (dbl -1 1) gen-program gen-program (dbl 0.01 0.1) (dbl 0.01 0.6))))

(defn- run-case [{:keys [v0 on off t1 t2]} opts]
  (let [w1 (a/write (a/timeline v0) t1 (a/shift t1 on) opts)
        w2 (a/write (:timeline w1) t2 (a/shift t2 off) opts)]
    {:timeline (:timeline w2) :calls (into (:calls w1) (:calls w2))}))

(defn- close? [x y] (<= (abs (- x y)) (* 1e-9 (max 1 (abs x) (abs y)))))

;; ---- properties of the mirror ------------------------------------------------------

(def write-is-continuous
  (prop/for-all [{:keys [v0 on t1 t2]} gen-case]
    (let [tl (:timeline (a/write (a/timeline v0) t1 (a/shift t1 on)))]
      (close? (a/value-at tl t2)
              (a/value-at (:timeline (a/write tl t2 [])) t2)))))

(def a-trigger-is-a-translation
  (prop/for-all [{:keys [v0 on t1]} gen-case
                 x (dbl 0 1)]
    (close? (a/value-at (:timeline (a/write (a/timeline v0) t1 (a/shift t1 on))) (+ t1 x))
            (a/value-at (:timeline (a/write (a/timeline v0) 0 on)) x))))

(def hold-freezes-the-value
  (prop/for-all [c gen-case
                 dt (dbl 0 0.5)
                 x (dbl 0 1)]
    (let [tl (:timeline (run-case c {:cancel-and-hold? true}))
          tc (+ (:t1 c) dt)
          {held :timeline v :value} (a/hold tl tc)]
      (and (every? #(<= (:time %) tc) (:events held))
           (close? v (a/value-at held (+ tc x)))))))

(def prune-keeps-the-future
  (prop/for-all [c gen-case
                 dt (dbl 0 1)
                 x (dbl 0 1)]
    (let [tl (:timeline (run-case c {:cancel-and-hold? true}))
          t (+ (:t1 c) dt)]
      (close? (a/value-at tl (+ t x)) (a/value-at (a/prune tl t) (+ t x))))))

(deftest the-timeline-mirror-holds-its-invariants
  (doseq [[nm p] {"write is continuous" write-is-continuous
                  "a trigger is a translation" a-trigger-is-a-translation
                  "hold freezes the value" hold-freezes-the-value
                  "prune keeps the future" prune-keeps-the-future}]
    (let [r (tc/quick-check 200 p)]
      (is (:pass? r) (str nm ": " (pr-str (get-in r [:shrunk :smallest])))))))

(deftest velocity-sets-how-far-a-sensitive-envelope-reaches
  (let [env  {:attack 0.01 :decay 0.01 :sustain 1 :release 1 :floor 0.4 :peak 1}
        held (fn [env velocity]
               (-> (a/timeline 0)
                   (a/write 0 (:on (a/adsr-program env velocity)))
                   :timeline
                   (a/value-at 0.5)))]
    (is (< (abs (- 0.7 (held (assoc env :velocity? true) 0.5))) 1e-6))
    (is (< (abs (- 0.4 (held (assoc env :velocity? true) 0))) 1e-6))
    (is (< (abs (- 1 (held env 0.5))) 1e-6) "other envelopes ignore velocity")))

(deftest an-adsr-renders-its-segments
  (let [{:keys [on off]} (a/adsr {:attack 0.01 :decay 0.2 :sustain 0.6 :release 0.3})
        tl (:timeline (a/write (a/timeline 0) 1 (a/shift 1 on)))
        v  #(a/value-at tl %)]
    (is (close? 0.5 (v 1.005)) "halfway up the attack")
    (is (close? 1.0 (v 1.01)) "peak at the end of the attack")
    (is (< 0.6 (v 1.1) 1.0) "decaying")
    (is (< (abs (- 0.6 (v 2.0))) 1e-6) "sustain")
    (let [released (:timeline (a/write tl 1.005 (a/shift 1.005 off)))]
      (is (close? 0.5 (a/value-at released 1.005)) "a gate off mid-attack holds where the attack was")
      (is (< (a/value-at released 1.3) 0.5) "then releases"))))

(deftest the-rules-name-what-the-browser-throws-for
  (is (= :unknown-method (a/call-error [:bogus 1 2])))
  (is (= :arity (a/call-error [:setValueAtTime 1])))
  (is (= :exponential-to-zero (a/call-error [:exponentialRampToValueAtTime 0 1])))
  (is (= :negative-time (a/call-error [:setValueAtTime 1 -1])))
  (is (= :negative-time-constant (a/call-error [:setTargetAtTime 1 0 -1])))
  (is (= :curve-too-short (a/call-error [:setValueCurveAtTime [1] 0 1])))
  (is (= :curve-duration (a/call-error [:setValueCurveAtTime [0 1] 0 0])))
  (is (= :event-inside-curve (a/program-error [[:setValueCurveAtTime [0 1] 0 1] [:setValueAtTime 1 0.5]])))
  (is (= :unsorted (a/program-error [[:setValueAtTime 1 1] [:setValueAtTime 0 0.5]])))
  (is (nil? (a/program-error [[:setValueAtTime 0 0] [:linearRampToValueAtTime 1 0.5]]))))

(deftest prune-preserves-value-after-target-and-curve
  (let [tl-target (:timeline (a/write (a/timeline 0) 0
                                      [[:setValueAtTime 0 0.05]
                                       [:setTargetAtTime 10 0.1 0.05]
                                       [:setTargetAtTime 0 0.3 0.1]
                                       [:setTargetAtTime 5 0.35 0.1]]))
        tl-curve  (:timeline (a/write (a/timeline 0) 0
                                      [[:setValueAtTime 0 0.05]
                                       [:setValueCurveAtTime [0 1] 0.1 0.2]
                                       [:setTargetAtTime 2 0.31 0.1]
                                       [:setTargetAtTime 3 0.35 0.1]]))]
    (is (close? (a/value-at tl-target 0.4) (a/value-at (a/prune tl-target 0.36) 0.4)))
    (is (close? (a/value-at tl-curve 0.4) (a/value-at (a/prune tl-curve 0.36) 0.4)))))

(deftest emulated-hold-keeps-ramps-at-tc-and-cancels-running-curves
  (let [tl-ramp (:timeline (a/write (a/timeline 0) 0 [[:linearRampToValueAtTime 1 0.5]]))
        w-ramp  (a/write tl-ramp 0.5 [[:setTargetAtTime 0 0.5 0.1]] {:cancel-and-hold? false})
        tl-curve (:timeline (a/write (a/timeline 0) 0 [[:setValueCurveAtTime [0 1] 0.1 0.2]]))
        w-curve  (a/write tl-curve 0.2 [[:setTargetAtTime 0 0.2 0.1]] {:cancel-and-hold? false})]
    (is (= [[:cancelScheduledValues 0.5]
            [:linearRampToValueAtTime 1 0.5]
            [:setValueAtTime 1 0.5]
            [:setTargetAtTime 0 0.5 0.1]]
           (:calls w-ramp)))
    (is (= [[:cancelScheduledValues 0.1]
            [:setValueAtTime 0.5 0.2]
            [:setTargetAtTime 0 0.2 0.1]]
           (:calls w-curve)))))

#?(:clj
   (deftest the-vocabulary-is-the-idl
     (let [model (edn/read-string (slurp (io/resource "blzr/engine/webaudio.edn")))]
       (is (= a/idl-methods
              (into {} (for [m (get-in model [:audio-param :members]) :when (= :method (:kind m))]
                         [(:name m) (mapv :name (:args m))])))))))

;; ---- against the browser ------------------------------------------------------------

#?(:cljs
   (do
     (def ^:private sr 48000)

     (defn- render
       "Replays `calls` on a ConstantSourceNode's offset (a-rate) and renders it."
       [v0 calls seconds]
       (let [ctx (js/OfflineAudioContext. 1 (* seconds sr) sr)
             cs  (js/ConstantSourceNode. ctx #js {:offset v0})
             p   (.-offset cs)]
         (doseq [[m & args] calls]
           (.apply (aget p (name m)) p (to-array (map #(if (vector? %) (js/Float32Array. (clj->js %)) %) args))))
         (.connect cs (.-destination ctx))
         (.start cs)
         (.then (.startRendering ctx) #(.getChannelData % 0))))

     (defn- max-error [tl ch]
       (let [rel (fn [want got] (/ (abs (- want got)) (max 1 (abs want))))]
         (loop [k 0, worst 0]
           (if (>= k (.-length ch))
             worst
             (let [got (aget ch k)
                   err (min (rel (a/value-at tl (/ k sr)) got)
                            (rel (a/value-at tl (/ (- k 0.5) sr)) got)
                            (rel (a/value-at tl (/ (+ k 0.5) sr)) got))]
               (recur (+ k 37) (max worst err)))))))

     (def ^:private boundary-step-case
       {:v0 -0.5
        :on [[:setTargetAtTime 2 0.046875 0.09375]
             [:setValueCurveAtTime [2 2 -0.5 -1.25 0.9375 2] 0.184375 0.03515625]]
        :off [[:setValueCurveAtTime [0.5 2 1.875] 0.0234375 0.04296875]
              [:setTargetAtTime 1.5 0.12890625 0.09375]
              [:exponentialRampToValueAtTime -1.25 0.25390625]
              [:setTargetAtTime -0.75 0.37890625 0.0859375]]
        :t1 0.0625
        :t2 0.6125})

     (def tolerance
       "Relative error allowed between Chrome's float32 rendering and the double
        mirror. Recursive setTargetAtTime plus fractional-sample startTime
        quantization reaches ~1e-3 on short time constants; every semantic
        mismatch found so far measured 3e-3 or more."
       2e-3)

     (deftest the-browser-renders-what-the-mirror-says
       (async done
         (let [cases (cons boundary-step-case (gen/sample gen-case 60))
               check (fn [c opts]
                       (let [{:keys [timeline calls]} (run-case c opts)]
                         (.then (render (:v0 c) calls 1.5) #(max-error timeline %))))]
           (-> (reduce (fn [p c]
                         (.then p (fn [worst]
                                    (-> (js/Promise.all #js [(check c {:cancel-and-hold? true})
                                                             (check c {:cancel-and-hold? false})])
                                        (.then (fn [[native emulated]]
                                                 (let [curve-cut? (= :curve (:case (a/hold (:timeline (a/write (a/timeline (:v0 c)) (:t1 c) (a/shift (:t1 c) (:on c)))) (:t2 c))))]
                                                   (is (<= native tolerance) (str "cancelAndHoldAtTime " (pr-str c)))
                                                   (when-not curve-cut?
                                                     (is (<= emulated tolerance) (str "emulated hold " (pr-str c))))
                                                   (max worst native))))))))
                       (js/Promise.resolve 0)
                       cases)
               (.then (fn [worst] (println "worst relative error vs Chrome:" worst) (done)))
               (.catch (fn [e] (is false (str e)) (done)))))))

     (deftest the-browser-throws-where-the-rules-say
       (let [ctx (js/OfflineAudioContext. 1 128 sr)
             p   (.-offset (js/ConstantSourceNode. ctx))
             throws? (fn [[m & args]]
                       (try (.apply (aget p (name m)) p (to-array (map #(if (vector? %) (js/Float32Array. (clj->js %)) %) args)))
                            false
                            (catch :default _ true)))]
         (doseq [call [[:exponentialRampToValueAtTime 0 1]
                       [:setValueAtTime 1 -1]
                       [:setTargetAtTime 1 0 -1]
                       [:setValueCurveAtTime [1] 0 1]
                       [:setValueCurveAtTime [0 1] 0 0]]]
           (is (some? (a/call-error call)) (pr-str call))
           (is (throws? call) (pr-str call)))
         (is (not (throws? [:setValueCurveAtTime [0 1] 2 1])))
         (is (throws? [:setValueAtTime 1 2.5]) "inside the curve just scheduled")))))
