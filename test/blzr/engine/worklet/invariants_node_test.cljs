(ns blzr.engine.worklet.invariants-node-test
  "Catalog-wide invariants of the AudioWorklet processors, rendered in Node
   through `blzr.engine.worklet.harness`. Cases are generated from the
   catalog: parameter ranges, enum options and handle counts. DSP_TRIALS sets
   the number of cases per property (`bb test:dsp` raises it), DSP_SEED
   replays a reported failure."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [blzr.engine.catalog :as catalog]
            [blzr.engine.dsp.envelope :as envelope]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(defn- env-number [k default]
  (let [v (aget js/process.env k)]
    (if (seq v) (js/parseInt v 10) default)))

(def ^:private spec-opts
  (cond-> {:num-tests (env-number "DSP_TRIALS" 25)}
    (env-number "DSP_SEED" nil) (assoc :seed (env-number "DSP_SEED" nil))))

(def ^:private worklet-nodes
  (into (sorted-map) (filter (comp :worklet-name val)) catalog/node-specs))

(def ^:private sources
  (into {}
        (for [[k {:keys [worklet-name]}] worklet-nodes]
          [k (.readFileSync fs (str "resources/blzr/engine/worklets/" worklet-name ".js") "utf8")])))

(def ^:private processor
  (memoize (fn [node-key sample-rate seed]
             (:class (h/load-processor (sources node-key) {:sample-rate sample-rate :seed seed})))))

(defn- output-channels [{:keys [worklet-options outputs]}]
  (or (:outputChannelCount worklet-options)
      (vec (repeat (max 1 (count outputs)) 1))))

;; What each processor promises. `:bound` takes the parameters and the input
;; peak and returns the largest |y| allowed on any output. `:smooth` names
;; gain-like parameters whose changes must add no transient. `:monotone` maps
;; a parameter to the direction the output energy moves when it rises, for
;; parameters `:monotone-within` accepts at the given sample rate.
;; `:self-oscillates?` marks parameters where the output no longer follows
;; the input, which the DC, monotonicity and transient claims do not cover.
(def ^:private claims
  {:mul      {:bound (fn [{:keys [b]} in] (* in (js/Math.abs (js/Math.fround b))))
              :silent? true
              :zero-mean? true}
   :add      {:bound (fn [{:keys [b]} in] (+ in (js/Math.abs b)))}
   :env      {:bound (fn [_ in] in)
              :silent? true
              :monotone {:attack :down :release :up}}
   ;; Uncompensated Stinchcombe diode (with 10 Hz feedback HPF) and Moog
   ;; transistor ladders; a fast cutoff sweep at full resonance stays below 3.
   ;; The invariant cases feed the same signal to the signal and trigger inputs.
   :hold     {:bound (fn [_ in] in)
              :silent? true}
   :adsr     {:bound (constantly 1)
              :silent? true}
   :lfo      {:bound (constantly 1)}
   :fm-op    {:bound (constantly 1)}
   ;; Seven voices in phase at mix 1 over the sqrt(7) normalisation.
   :supersaw {:bound (constantly (js/Math.sqrt 7))}
   :comb     {:bound (fn [{:keys [feedback]} in] (/ in (- 1 (min 0.995 (js/Math.abs feedback)))))
              :silent? true
              :zero-mean? true
              :settle-s (fn [{:keys [frequency detune feedback]}]
                          (let [f (max 20 (* frequency (js/Math.pow 2 (/ detune 1200))))
                                gain (js/Math.abs feedback)]
                            (max 0.5 (/ 10 (* f (- (js/Math.log (max 1e-9 gain))))))))}
   :wavefold {:bound (fn [_ in] (max 1 in))
              :silent? true
              :zero-mean? true
              ;; The crusher's held input aliases to sub-audio frequencies.
              :self-oscillates? (fn [{:keys [mode]}] (= mode "crush"))}
   :mux      {:bound (fn [_ in] in)
              :silent? true
              :zero-mean? true}
   :slew     {:bound (fn [_ in] in)
              :silent? true
              :monotone {:rise :down :fall :up}}
   :cmp      {:bound (constantly 1)
              :monotone {:threshold :down}
              :monotone-within (fn [{:keys [threshold]} _] (>= threshold 0))}
   ;; Within ±1 at a constant frequency (see the VCO contract). FM that
   ;; changes the slope within a sample and sync near Nyquist leave corners
   ;; uncorrected; a search over the parameter space peaked at 1.3.
   :vco      {:bound (constantly 1.5)}
   :ladder   {:bound (constantly 3)
              :silent? true
              :zero-mean? true
              :settle-s (fn [{:keys [mode frequency detune resonance drive]}]
                          (if (= mode "diode")
                            2.5
                            ;; Five decay times of the ringing pole; with
                            ;; k = 4 (1 - u), it decays at u/4 of the cutoff.
                            (let [fc (max 10 (* frequency (js/Math.pow 2 (/ detune 1200))))
                                  u (js/Math.pow 10 (* -2.5 resonance))
                                  stretch (if (= mode "ota") (max 1 (/ drive 2)) 1)]
                              (max 0.5 (/ (* 5 4 stretch) (* 2 js/Math.PI fc u))))))
              :smooth #{:drive}
              :monotone {:frequency :up}
              :monotone-within (fn [{:keys [frequency detune]} sample-rate]
                                 (<= (* frequency (js/Math.pow 2 (/ detune 1200))) (/ sample-rate 4)))
              :self-oscillates? (fn [{:keys [mode resonance]}]
                                  (and (#{"transistor" "ota"} mode) (>= resonance 0.95)))}
   :svf      {:bound (constantly 6)
              :silent? true
              :zero-mean? true
              :settle-s (fn [{:keys [frequency detune resonance drive]}]
                          (let [fc (max 10 (* frequency (js/Math.pow 2 (/ detune 1200))))
                                two-r (* js/Math.SQRT2 (js/Math.pow 10 (* -2 resonance)))]
                            (max 0.5 (/ (* 10 (max 1 (/ drive 2))) (* 2 js/Math.PI fc two-r)))))
              :smooth #{:drive}
              :monotone {:frequency :up}
              :monotone-within (fn [{:keys [frequency detune]} sample-rate]
                                 (<= (* frequency (js/Math.pow 2 (/ detune 1200))) (/ sample-rate 4)))
              :self-oscillates? (fn [{:keys [resonance]}] (>= resonance 0.95))}
   :svf-hplp {:bound (constantly 12)
              :silent? true
              :zero-mean? true
              :settle-s (fn [{:keys [hpFrequency hpDetune hpResonance lpFrequency lpDetune lpResonance drive]}]
                          (let [stage (fn [frequency detune resonance]
                                        (let [fc (max 10 (* frequency (js/Math.pow 2 (/ detune 1200))))
                                              two-r (* js/Math.SQRT2 (js/Math.pow 10 (* -2 resonance)))]
                                          (/ (* 10 (max 1 (/ drive 2))) (* 2 js/Math.PI fc two-r))))]
                            (max 0.5 (stage hpFrequency hpDetune hpResonance) (stage lpFrequency lpDetune lpResonance))))
              :smooth #{:drive}
              :monotone {:lpFrequency :up}
              :monotone-within (fn [{:keys [lpFrequency lpDetune hpResonance]} sample-rate]
                                 (and (<= (* lpFrequency (js/Math.pow 2 (/ lpDetune 1200))) (/ sample-rate 4))
                                      (< hpResonance 0.5)))
              :self-oscillates? (fn [{:keys [hpResonance lpResonance]}]
                                  (or (>= hpResonance 0.95) (>= lpResonance 0.95)))}
   :korg35   {:bound (constantly 6)
              :silent? true
              :zero-mean? true
              :settle-s (fn [{:keys [frequency detune resonance]}]
                          (let [fc (max 10 (* frequency (js/Math.pow 2 (/ detune 1200))))
                                two-minus-k (* 2 (js/Math.pow 10 (* -2 resonance)))]
                            (max 0.5 (/ 10 (* 2 js/Math.PI fc two-minus-k)))))
              :smooth #{:drive}
              :monotone {:frequency :up}
              :monotone-within (fn [{:keys [mode frequency detune]} sample-rate]
                                 (and (= mode "lowpass")
                                      (<= (* frequency (js/Math.pow 2 (/ detune 1200))) (/ sample-rate 4))))
              :self-oscillates? (fn [{:keys [resonance]}] (>= resonance 0.95))}
   ;; Each filter's L1 norm times its scale, at 96 kHz where both are largest.
   :noise    {:bound (fn [{:keys [type]} _] ({"white" 1 "pink" 11.28 "brown" 4.95} type))}
   :granular {:bound (fn [{:keys [density grainMs]} in]
                       (* in (min 64 (inc (js/Math.ceil (* density grainMs 0.001))))))}})

(def ^:private sample-rates [44100 48000 96000])

(defn- resolve-limit [v sample-rate]
  (case v
    :nyquist (/ sample-rate 2)
    :-nyquist (- (/ sample-rate 2))
    v))

(defn- gen-number [{:keys [min max default scale]} sample-rate]
  (let [lo (resolve-limit min sample-rate)
        hi (resolve-limit max sample-rate)
        between (if (and (= scale :log) (pos? lo))
                  (gen/fmap js/Math.exp (gen/double* {:min (js/Math.log lo) :max (js/Math.log hi)
                                                      :NaN? false :infinite? false}))
                  (gen/double* {:min lo :max hi :NaN? false :infinite? false}))]
    (gen/frequency [[1 (gen/elements (distinct [lo hi default]))]
                    [4 between]])))

(defn- gen-params [node-key sample-rate]
  (let [params (:params (worklet-nodes node-key))]
    (apply gen/hash-map
           (mapcat (fn [[k p]]
                     [k (case (:type p)
                          :enum (gen/elements (:options p))
                          (gen-number p sample-rate))])
                   params))))

(def ^:private gen-amplitude
  (gen/frequency [[1 (gen/return 1)]
                  [3 (gen/fmap #(js/Math.pow 10 %) (gen/double* {:min -3 :max 0 :NaN? false}))]]))

(defn- gen-input [sample-rate]
  (gen/hash-map :kind (gen/elements [:silence :impulse :dc :sine :square :noise])
                :amplitude gen-amplitude
                :frequency (gen/fmap js/Math.exp (gen/double* {:min (js/Math.log 20)
                                                               :max (js/Math.log (* 0.45 sample-rate))
                                                               :NaN? false}))
                :sample-rate (gen/return sample-rate)
                :seed gen/nat))

(defn- gen-case [node-keys]
  (gen/let [node-key (gen/elements node-keys)
            sample-rate (gen/elements sample-rates)
            params (gen-params node-key sample-rate)
            input (gen-input sample-rate)
            seed gen/nat]
    {:node node-key :sample-rate sample-rate :params params :input input :seed seed}))

(defn- render
  "Renders a case. A node without inputs gets its stimulus the way the
   runtime delivers it: the granular worklet a seeded noise sample and the
   Tukey envelope table."
  [{:keys [node sample-rate params seed]} input frames]
  (let [spec (worklet-nodes node)
        option-keys (:processor-options spec)
        audio-params (into {} (remove (comp (set option-keys) key)) params)
        sample (h/signal {:kind :noise :seed seed} sample-rate)]
    (h/render (processor node sample-rate seed)
              {:frames frames
               :inputs (vec (repeat (count (:inputs spec)) [input]))
               :params audio-params
               :options (not-empty (select-keys params option-keys))
               :output-channels (output-channels spec)
               :messages (when (= node :granular)
                           [{:type "sample" :data sample :frames (.-length sample)}
                            {:type "envelope" :table (envelope/tukey-envelope {})}])})))

(defn- channels [outputs] (apply concat outputs))

(defn- input-peak [{:keys [node]} input]
  (if (seq (:inputs (worklet-nodes node))) (h/peak input) 1))

(def ^:private frames 4096)

(defn- self-oscillates? [{:keys [node params]}]
  ((get-in claims [node :self-oscillates?] (constantly false)) params))

(defn- nodes-claiming [k]
  (vec (sort (keep (fn [[n c]] (when (k c) n)) claims))))

(deftest catalog-matches-processors
  (doseq [[k spec] worklet-nodes
          :let [{proc-name :name cls :class} (h/load-processor (sources k) {:sample-rate 48000})
                descs (h/descriptors cls)
                audio-params (into {} (filter (comp #{:audio-param} :type val)) (:params spec))]]
    (testing (name k)
      (is (contains? claims k) "every worklet node states its claims")
      (is (= (:worklet-name spec) proc-name))
      (is (= (set (keys audio-params)) (set (keys descs))))
      (doseq [[p {:keys [min max default]}] audio-params
              :let [d (descs p)]
              :when d]
        (is (= default (:default d)) (str p " default"))
        (is (<= (:min d) (resolve-limit min 48000) (resolve-limit max 48000) (:max d))
            (str p " range inside the descriptor")))
      (doseq [o (:processor-options spec)]
        (is (= :enum (get-in spec [:params o :type])) (str o " is an enum"))))))

(defspec outputs-stay-finite-and-bounded spec-opts
  (prop/for-all [c (gen-case (vec (keys worklet-nodes)))]
    (let [input (h/signal (:input c) frames)
          bound (+ 1e-37 (* (+ 1 1e-6) ((get-in claims [(:node c) :bound]) (:params c) (input-peak c input))))]
      (every? #(and (h/finite? %) (<= (h/peak %) bound))
              (channels (render c input frames))))))

(defspec silence-in-silence-out spec-opts
  (prop/for-all [c (gen-case (nodes-claiming :silent?))]
    (every? #(zero? (h/peak %))
            (channels (render c (h/signal {:kind :silence} frames) frames)))))

(defn- settle-s [{:keys [node params]}]
  ((get-in claims [node :settle-s] (constantly 0.5)) params))

;; Cases that ring longer are left out: rendering them costs seconds each.
(def ^:private max-settle-s 4)

(defspec zero-mean-in-no-dc-out spec-opts
  (prop/for-all [c (gen/such-that #(and (not (self-oscillates? %)) (<= (settle-s %) max-settle-s))
                                 (gen-case (nodes-claiming :zero-mean?))
                                 100)
                 cycles (gen/choose 3 1000)]
    (let [window 8192
          sr (:sample-rate c)
          amplitude (get-in c [:input :amplitude])
          settle-s (settle-s c)
          from (* window (js/Math.ceil (/ (* settle-s sr) window)))
          n (+ from window)
          input (h/signal {:kind :sine :amplitude amplitude
                           :frequency (/ (* cycles sr) window) :sample-rate sr}
                          n)]
      (every? #(<= (js/Math.abs (h/mean % from))
                   (+ (* 1e-4 amplitude) (* 0.01 (h/peak % from))))
              (channels (render c input n))))))

;; `blzr.engine.runtime/set-param!` moves an AudioParam with setTargetAtTime;
;; 20 ms is its time constant for every worklet parameter.
(def ^:private smoothing-tc 0.020)

(defn- param-change
  "A parameter array that holds `from` until frame `at`, then approaches `to`
   the way setTargetAtTime does."
  [from to at n sample-rate]
  (let [a (js/Float32Array. n)
        tc (* smoothing-tc sample-rate)]
    (dotimes [i n]
      (aset a i (if (< i at) from (+ to (* (- from to) (js/Math.exp (- (/ (- i at) tc))))))))
    a))

(defn- gen-change [node-keys]
  (gen/let [c (gen-case node-keys)
            to (gen-params (:node c) (:sample-rate c))]
    (assoc c :to to)))

(defn- audio-params [node]
  (keep (fn [[k p]] (when (= :audio-param (:type p)) k)) (get-in worklet-nodes [node :params])))

(def ^:private change-at 2048)
(def ^:private change-frames 8192)

(defn- render-change [{:keys [params sample-rate] :as c} k to input]
  (render (assoc-in c [:params k] (param-change (params k) to change-at change-frames sample-rate))
          input change-frames))

(defspec parameter-changes-stay-bounded spec-opts
  (prop/for-all [c (gen-change (vec (filter (comp seq audio-params) (keys worklet-nodes))))]
    (let [{:keys [node params to]} c
          input (h/signal (:input c) change-frames)
          bound-of #((get-in claims [node :bound]) % (input-peak c input))]
      (every? (fn [k]
                (let [bound (+ 1e-37 (* (+ 1 1e-6) (max (bound-of params) (bound-of (assoc params k (to k))))))]
                  (every? #(and (h/finite? %) (<= (h/peak %) bound))
                          (channels (render-change c k (to k) input)))))
              (audio-params node)))))

(defspec gain-changes-add-no-transient spec-opts
  (prop/for-all [c (gen/such-that (complement self-oscillates?) (gen-change (nodes-claiming :smooth)))]
    (let [{:keys [node params sample-rate to]} c
          settle (+ change-at (* 6 smoothing-tc sample-rate))
          input (h/signal (assoc (:input c) :kind :sine) change-frames)
          steady (fn [k v] (channels (render (assoc-in c [:params k] v) input change-frames)))]
      (every? (fn [k]
                (let [jumps (map #(h/max-step % change-at settle) (channels (render-change c k (to k) input)))
                      before (map #(h/max-step % 1024 change-at) (steady k (params k)))
                      after (map #(h/max-step % 1024 change-frames) (steady k (to k)))]
                  (every? true? (map (fn [j b a] (<= j (+ 1e-6 (* 2 (max b a))))) jumps before after))))
              (get-in claims [node :smooth])))))

(defn- impulse-energy [c n]
  (let [ch (first (first (render c (h/signal (assoc (:input c) :kind :impulse) n) n)))]
    (* n (js/Math.pow (h/rms ch) 2))))

(defspec declared-monotonicity spec-opts
  (prop/for-all [c (gen/such-that (complement self-oscillates?) (gen-case (nodes-claiming :monotone)))
                 ratio (gen/double* {:min 1.05 :max 4 :NaN? false})]
    (let [{:keys [node params sample-rate]} c
          within? #((get-in claims [node :monotone-within] (constantly true)) % sample-rate)
          n 32768]
      (every? (fn [[k direction]]
                (let [hi (min (* (params k) ratio)
                              (resolve-limit (get-in worklet-nodes [node :params k :max]) sample-rate))
                      c' (assoc-in c [:params k] hi)]
                  (or (not (and (within? params) (within? (:params c'))))
                      (let [a (impulse-energy c n)
                            b (impulse-energy c' n)]
                        (if (= direction :up)
                          (>= b (* a (- 1 1e-3)))
                          (<= b (* a (+ 1 1e-3))))))))
              (get-in claims [node :monotone])))))
