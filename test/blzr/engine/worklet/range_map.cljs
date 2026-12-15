(ns blzr.engine.worklet.range-map
  "Useful-range map of the AudioWorklet parameters. Each sweep moves one
   parameter along its slider, renders the processor at every position and
   measures a metric in perceptual units (octaves, dB, log2 seconds). The
   curve is summarised per slider scale:

   - `:span`: metric change from one end of the slider to the other;
   - `:dead`: share of the slider whose local slope is under a tenth of the
     mean slope, where moving the slider changes little;
   - `:jump`: largest local slope over the mean slope; above 4 a small move
     changes a lot;
   - `:cv`: coefficient of variation of the local slope; 0 is a slider whose
     metric changes evenly.

   Run with `bb dsp:range-map`; it prints a table and writes
   `target/range-map.edn`."
  (:require [clojure.string :as str]
            [blzr.engine.catalog :as catalog]
            [blzr.engine.dsp.envelope :as envelope]
            [blzr.engine.worklet.harness :as h]))

(def ^:private fs (js/require "fs"))

(def ^:private sample-rate 48000)

(def ^:private positions
  (mapv #(/ % 64) (range 65)))

(def ^:private processor
  (memoize
   (fn [worklet-name]
     (:class (h/load-processor
              (.readFileSync fs (str "resources/blzr/engine/worklets/" worklet-name ".js") "utf8")
              {:sample-rate sample-rate})))))

(defn- spec-param [node-key param]
  (get-in catalog/node-specs [node-key :params param]))

(def ^:private zero-zone
  "Share of a log slider from zero that reads as exactly zero; mirrors
   `app.node-shell.logic` in blzr."
  0.02)

(defn bar->value
  "Value at slider position `t` for `scale`, as blzr's node shell maps it."
  [{:keys [min max]} scale t]
  (cond
    (= scale :linear) (+ min (* t (- max min)))
    (pos? min) (* min (js/Math.pow (/ max min) t))
    (<= t zero-zone) 0
    :else (let [floor (js/Math.min 1 (/ max 1000))]
            (* floor (js/Math.pow (/ max floor) (/ (- t zero-zone) (- 1 zero-zone)))))))

(defn- db [x] (* 20 (js/Math.log10 x)))

;; Ladder

(def ^:private small-signal 1e-4)

(defn- ladder-render [mode params frames input]
  (mapv first (h/render (processor "ladder-processor")
                        {:frames frames :inputs [[input]] :params params
                         :options {:mode mode} :output-channels [1 1 1 1]})))

(defn- ladder-ir
  "Small-signal impulse response of the 24 dB output."
  [mode params]
  (let [frames (if (or (< (:frequency params) 200) (pos? (:resonance params 0)))
                 (* 2 sample-rate)
                 32768)]
    (first (ladder-render mode params frames
                          (h/signal {:kind :impulse :amplitude small-signal} frames)))))

(defn- gain-db [ir f]
  (- (h/magnitude-db ir f sample-rate) (db small-signal)))

(def ^:private top-hz (* 0.45 sample-rate))

(defn- falls-below
  "log2 of the frequency where the response first sits `drop-db` under its
   DC gain, by bisection on a monotone response; log2 of `top-hz` when it
   never does."
  [ir drop-db]
  (let [target (- (gain-db ir 0) drop-db)
        below? #(< (gain-db ir (js/Math.pow 2 %)) target)]
    (if-not (below? (js/Math.log2 top-hz))
      (js/Math.log2 top-hz)
      (loop [lo 0 hi (js/Math.log2 top-hz) i 0]
        (if (= i 24)
          (/ (+ lo hi) 2)
          (let [mid (/ (+ lo hi) 2)]
            (if (below? mid) (recur lo mid (inc i)) (recur mid hi (inc i)))))))))

(defn- ladder-cutoff [mode]
  (fn [frequency]
    {:octaves (falls-below (ladder-ir mode {:frequency frequency :resonance 0}) 10)}))

(defn- ladder-resonance
  "Peak height over the passband an octave and a half under the cutoff, and
   that passband against DC, at a 1 kHz cutoff."
  [mode]
  (fn [resonance]
    (let [fc 1000
          ir (ladder-ir mode {:frequency fc :resonance resonance})
          peak (apply max (map #(gain-db ir (* fc (js/Math.pow 2 (/ % 48)))) (range -48 49 2)))
          passband (gain-db ir (/ fc (js/Math.pow 2 1.5)))]
      {:peak-db (- peak passband)
       :passband-db (- passband (gain-db ir 0))})))

(def ^:private fft-size 8192)
(def ^:private fundamental-bin 19)

(defn- harmonic-distortion-db
  "Power outside the fundamental over the fundamental, from a Welch spectrum
   of a sine placed on bin `fundamental-bin`."
  [^js y]
  (let [spectrum (h/power-spectrum (.subarray y fft-size) fft-size)
        fundamental? #(<= (js/Math.abs (- % fundamental-bin)) 3)
        sum (fn [pred] (reduce + (keep #(when (pred %) (aget spectrum %)) (range 4 (.-length spectrum)))))]
    (* 10 (js/Math.log10 (/ (sum (complement fundamental?)) (sum fundamental?))))))

(defn- ladder-drive
  "Distortion and level of a 111 Hz sine at `amplitude` through a 5 kHz
   cutoff without resonance."
  [mode amplitude]
  (fn [drive]
    (let [frames (* 8 fft-size)
          input (h/signal {:kind :sine :amplitude amplitude :sample-rate sample-rate
                           :frequency (/ (* fundamental-bin sample-rate) fft-size)}
                          frames)
          y (first (ladder-render mode {:frequency 5000 :resonance 0 :drive drive} frames input))]
      {:thd-db (harmonic-distortion-db y)
       :level-db (- (db (h/rms y fft-size)) (db (/ amplitude js/Math.SQRT2)))})))

;; SVF

(defn- svf-render [params frames input]
  (mapv first (h/render (processor "svf-processor")
                        {:frames frames :inputs [[input]] :params params
                         :output-channels [1 1 1 1]})))

(defn- svf-ir [params]
  (let [frames (if (or (< (:frequency params) 200) (pos? (:resonance params 0)))
                 (* 2 sample-rate)
                 32768)]
    (first (svf-render params frames
                       (h/signal {:kind :impulse :amplitude small-signal} frames)))))

(defn- svf-cutoff [frequency]
  {:octaves (falls-below (svf-ir {:frequency frequency :resonance 0}) 10)})

(defn- svf-resonance [resonance]
  (let [fc 1000
        ir (svf-ir {:frequency fc :resonance resonance})
        peak (apply max (map #(gain-db ir (* fc (js/Math.pow 2 (/ % 48)))) (range -48 49 2)))
        passband (gain-db ir (/ fc 8))]
    {:peak-db (- peak passband)}))

(defn- svf-drive [amplitude]
  (fn [drive]
    (let [frames (* 8 fft-size)
          input (h/signal {:kind :sine :amplitude amplitude :sample-rate sample-rate
                           :frequency (/ (* fundamental-bin sample-rate) fft-size)}
                          frames)
          y (first (svf-render {:frequency 5000 :resonance 0 :drive drive} frames input))]
      {:thd-db (harmonic-distortion-db y)
       :level-db (- (db (h/rms y fft-size)) (db (/ amplitude js/Math.SQRT2)))})))

;; Korg35

(defn- korg35-render [mode params frames input]
  (ffirst (h/render (processor "korg35-processor")
                    {:frames frames :inputs [[input]] :params params
                     :options {:mode mode} :output-channels [1]})))

(defn- korg35-ir [mode params]
  (let [frames (if (or (< (:frequency params) 200) (pos? (:resonance params 0)))
                 (* 2 sample-rate)
                 32768)]
    (korg35-render mode params frames
                   (h/signal {:kind :impulse :amplitude small-signal} frames))))

(defn- korg35-cutoff [mode]
  (fn [frequency]
    {:octaves (falls-below (korg35-ir mode {:frequency frequency :resonance 0}) 10)}))

(defn- korg35-resonance [mode]
  (fn [resonance]
    (let [fc 1000
          ir (korg35-ir mode {:frequency fc :resonance resonance})
          peak (apply max (map #(gain-db ir (* fc (js/Math.pow 2 (/ % 48)))) (range -48 49 2)))
          ref-f (if (= mode "lowpass") (/ fc 8) (* fc 8))]
      {:peak-db (- peak (gain-db ir ref-f))})))

(defn- korg35-drive [mode amplitude]
  (fn [drive]
    (let [frames (* 8 fft-size)
          input (h/signal {:kind :sine :amplitude amplitude :sample-rate sample-rate
                           :frequency (/ (* fundamental-bin sample-rate) fft-size)}
                          frames)
          y (korg35-render mode {:frequency 5000 :resonance 0 :drive drive} frames input)]
      {:thd-db (harmonic-distortion-db y)
       :level-db (- (db (h/rms y fft-size)) (db (/ amplitude js/Math.SQRT2)))})))

;; Envelope follower

(defn- lag-step-render
  "A unit step held long enough to cover 10–90 % at `up`, then released, through
   a lag processor whose rise and fall parameters are `up-key` and `down-key`."
  [worklet-name [up-key up] [down-key down]]
  (let [high (js/Math.round (* 4 up sample-rate))
        frames (js/Math.ceil (+ high (* 4 down sample-rate)))
        input (doto (js/Float32Array. frames) (.fill 1 0 high))]
    {:high high
     :out (ffirst (h/render (processor worklet-name)
                            {:frames frames :inputs [[input]]
                             :params {up-key up down-key down}}))}))

(defn- first-frame [pred ^js a from]
  (some #(when (pred (aget a %)) %) (range from (.-length a))))

(defn- lag-time
  "log2 seconds of the 10–90 % rise (`param` = `up-key`) or the 90–10 % fall,
   with the other time constant at `other`."
  [worklet-name up-key down-key other param]
  (fn [v]
    (let [rising? (= param up-key)
          {:keys [high out]} (lag-step-render worklet-name
                                              [up-key (if rising? v other)]
                                              [down-key (if rising? other v)])
          [from a b cross] (if rising?
                             [0 0.1 0.9 >=]
                             [high 0.9 0.1 <=])
          frames (- (first-frame #(cross % b) out from) (first-frame #(cross % a) out from))]
      {:log2-s (js/Math.log2 (/ (max frames 1) sample-rate))})))

(def ^:private env-time (partial lag-time "env-follow-processor" :attack :release 0.005))

(def ^:private slew-time (partial lag-time "slew-processor" :rise :fall 0.005))

;; Granular

(def ^:private granular-sample (h/signal {:kind :noise :seed 7} (* 2 sample-rate)))

(defn- granular-render [params on-post]
  (h/render (processor "granular-processor")
            {:frames (* 4 sample-rate) :inputs [] :output-channels [2]
             :params params
             :on-post on-post
             :messages [{:type "sample" :data granular-sample :frames (.-length granular-sample)}
                        {:type "envelope" :table (envelope/tukey-envelope {})}
                        {:type "subscribe" :key "grains"}]}))

(defn- granular-posts [params]
  (let [posts (atom [])]
    (granular-render params #(swap! posts conj (js/Array.from (.-positions ^js %))))
    (drop 40 @posts)))

(defn- granular-overlap
  "log2 of the mean number of sounding grains, and the output level against
   the source at the centre pan."
  [param]
  (fn [v]
    (let [params {param v}
          posts (atom [])
          [[left]] (granular-render params #(swap! posts conj (.. ^js % -positions -length)))
          settled (drop 40 @posts)
          grains (/ (reduce + settled) (max 1 (count settled)))]
      {:log2-grains (js/Math.log2 (max grains (/ 1 64)))
       :level-db (db (max 1e-6 (/ (h/rms left sample-rate)
                                  (* (h/rms granular-sample) js/Math.SQRT1_2))))})))

(defn- granular-scan-spread
  "Circular variance of the grain read positions: 0 at one position, 1 when
   they cover the sample evenly."
  [v]
  (let [angles (for [p (apply concat (granular-posts {:density 200 :grainMs 20 :scanSpray v}))]
                 (* 2 js/Math.PI p))
        n (max 1 (count angles))
        c (/ (reduce + (map js/Math.cos angles)) n)
        s (/ (reduce + (map js/Math.sin angles)) n)]
    {:spread (- 1 (js/Math.sqrt (+ (* c c) (* s s))))}))

(defn- correlation [^js a ^js b from]
  (let [n (.-length a)]
    (loop [i from ab 0 aa 0 bb 0]
      (if (< i n)
        (let [x (aget a i) y (aget b i)]
          (recur (inc i) (+ ab (* x y)) (+ aa (* x x)) (+ bb (* y y))))
        (/ ab (js/Math.sqrt (* aa bb)))))))

(defn- granular-width
  "One minus the correlation of left and right, uncorrelated grains."
  [v]
  (let [[[left right]] (granular-render {:density 50 :grainMs 80 :scanSpray 0.5 :panSpray v} nil)]
    {:width (- 1 (correlation left right sample-rate))}))

;; VCO

(defn- vco-render [params frames & [fm]]
  (h/render (processor "vco-processor")
            {:frames frames :inputs [(when fm [fm]) nil] :params params
             :output-channels [1 1 1 1]}))

(defn- pulse-at [pw]
  (get-in (vco-render {:frequency (/ (* fundamental-bin sample-rate) fft-size) :pw pw} (* 2 fft-size))
          [1 0]))

(defn- fundamental-power [^js pulse]
  (let [spectrum (h/power-spectrum (.subarray pulse fft-size) fft-size)]
    (reduce + (map #(aget spectrum %) (range (- fundamental-bin 3) (+ fundamental-bin 4))))))

(defn- vco-pulse
  "AC level of the pulse and level of its fundamental, in dB against the
   square wave's."
  [pw]
  (let [pulse (pulse-at pw)
        ac (js/Math.sqrt (max 0 (- (js/Math.pow (h/rms pulse fft-size) 2)
                                   (js/Math.pow (h/mean pulse fft-size) 2))))]
    {:ac-db (db (max 1e-6 ac))
     :fundamental-db (* 10 (js/Math.log10 (max 1e-12 (/ (fundamental-power pulse)
                                                        (fundamental-power (pulse-at 0.5))))))}))

(defn- vco-fm-spread
  "log2 of the RMS spread of the sine's spectrum around its centroid, with a
   modulator at the carrier frequency (1:1)."
  [index]
  (let [f0 (/ (* fundamental-bin sample-rate) fft-size)
        frames (* 4 fft-size)
        modulator (h/signal {:kind :sine :frequency f0 :sample-rate sample-rate} frames)
        [_ _ _ [sine]] (vco-render {:frequency f0 :index index} frames modulator)
        spectrum (h/power-spectrum (.subarray sine fft-size) fft-size)
        bins (range (.-length spectrum))
        total (reduce + (map #(aget spectrum %) bins))
        hz #(/ (* % sample-rate) fft-size)
        centroid (/ (reduce + (map #(* (hz %) (aget spectrum %)) bins)) total)
        spread (js/Math.sqrt (/ (reduce + (map #(* (js/Math.pow (- (hz %) centroid) 2) (aget spectrum %)) bins))
                                total))]
    {:log2-spread (js/Math.log2 (max spread 1))}))

;; Sweeps

(def sweeps
  "Each sweep: the node and parameter, a label, and `measure` from a
   parameter value to a map of metrics."
  [{:node :ladder :param :frequency :label "diode, -10 dB point" :measure (ladder-cutoff "diode")}
   {:node :ladder :param :frequency :label "transistor, -10 dB point" :measure (ladder-cutoff "transistor")}
   {:node :ladder :param :frequency :label "ota, -10 dB point" :measure (ladder-cutoff "ota")}
   {:node :ladder :param :resonance :label "diode, fc 1 kHz" :scales [:linear] :measure (ladder-resonance "diode")}
   {:node :ladder :param :resonance :label "transistor, fc 1 kHz" :scales [:linear] :measure (ladder-resonance "transistor")}
   {:node :ladder :param :resonance :label "ota, fc 1 kHz" :scales [:linear] :measure (ladder-resonance "ota")}
   {:node :ladder :param :drive :label "diode, sine -6 dBFS" :measure (ladder-drive "diode" 0.5)}
   {:node :ladder :param :drive :label "transistor, sine -6 dBFS" :measure (ladder-drive "transistor" 0.5)}
   {:node :ladder :param :drive :label "ota, sine -6 dBFS" :measure (ladder-drive "ota" 0.5)}
   {:node :ladder :param :drive :label "transistor, sine -26 dBFS" :measure (ladder-drive "transistor" 0.05)}
   {:node :svf :param :frequency :label "lp, -10 dB point" :measure svf-cutoff}
   {:node :svf :param :resonance :label "lp, fc 1 kHz" :scales [:linear] :measure svf-resonance}
   {:node :svf :param :drive :label "lp, sine -6 dBFS" :measure (svf-drive 0.5)}
   {:node :korg35 :param :frequency :label "lowpass, -10 dB point" :measure (korg35-cutoff "lowpass")}
   {:node :korg35 :param :resonance :label "lowpass, fc 1 kHz" :scales [:linear] :measure (korg35-resonance "lowpass")}
   {:node :korg35 :param :resonance :label "highpass, fc 1 kHz" :scales [:linear] :measure (korg35-resonance "highpass")}
   {:node :korg35 :param :drive :label "lowpass, sine -6 dBFS" :measure (korg35-drive "lowpass" 0.5)}
   {:node :env :param :attack :label "10-90 % rise" :measure (env-time :attack)}
   {:node :env :param :release :label "90-10 % fall" :measure (env-time :release)}
   {:node :slew :param :rise :label "10-90 % rise" :measure (slew-time :rise)}
   {:node :slew :param :fall :label "90-10 % fall" :measure (slew-time :fall)}
   {:node :vco :param :pw :label "pulse, 111 Hz" :measure vco-pulse}
   {:node :vco :param :index :label "sine, 1:1 modulator" :measure vco-fm-spread}
   {:node :granular :param :density :label "grain 80 ms" :measure (granular-overlap :density)}
   {:node :granular :param :grainMs :label "density 20/s" :measure (granular-overlap :grainMs)}
   {:node :granular :param :scanSpray :label "read positions" :measure granular-scan-spread}
   {:node :granular :param :panSpray :label "stereo width" :measure granular-width}])

(defn summary
  "Slope statistics of `ys` over evenly spaced slider positions."
  [ys]
  (let [slopes (mapv #(js/Math.abs (- %2 %1)) ys (rest ys))
        n (count slopes)
        mean (/ (reduce + slopes) n)
        sd (js/Math.sqrt (/ (reduce + (map #(js/Math.pow (- % mean) 2) slopes)) n))]
    (if (zero? mean)
      {:span 0 :dead 1 :jump 0 :cv 0}
      {:span (- (peek ys) (first ys))
       :dead (/ (count (filter #(< % (* 0.1 mean)) slopes)) n)
       :jump (/ (apply max slopes) mean)
       :cv (/ sd mean)})))

(defn- scales-for [{:keys [scale]}]
  (distinct [(or scale :linear) (if (= scale :log) :linear :log)]))

(defn run-sweep [{:keys [node param measure scales] :as sweep}]
  (let [spec (spec-param node param)]
    (assoc (select-keys sweep [:node :param :label])
           :catalog-scale (or (:scale spec) :linear)
           :range [(:min spec) (:max spec)]
           :scales (into {}
                         (for [scale (or scales (scales-for spec))]
                           (let [values (mapv #(bar->value spec scale %) positions)
                                 points (mapv measure values)
                                 metrics (keys (first points))]
                             [scale {:values values
                                     :metrics (into {} (for [k metrics]
                                                         (let [ys (mapv k points)]
                                                           [k {:curve ys :summary (summary ys)}])))}]))))))

(defn- fmt [x] (if (number? x) (.toFixed x 2) (str x)))

(defn- table [results]
  (str/join
   "\n"
   (for [{:keys [node param label catalog-scale scales]} results
         [scale {:keys [metrics]}] scales
         [metric {{:keys [span dead jump cv]} :summary}] metrics]
     (str/join " | " [(str node " " param) label (str scale (when (= scale catalog-scale) "*"))
                      (name metric) (fmt span) (fmt dead) (fmt jump) (fmt cv)]))))

(defn main [& _]
  (let [results (mapv (fn [s]
                        (let [t0 (js/Date.now)
                              r (run-sweep s)]
                          (js/console.error (str (:node s) " " (:param s) " " (:label s) ": "
                                                 (- (js/Date.now) t0) " ms"))
                          r))
                      sweeps)]
    (.writeFileSync fs "target/range-map.edn" (pr-str results))
    (println "node param | sweep | scale (* catalog) | metric | span | dead | jump | cv")
    (println (table results))))
