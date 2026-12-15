(ns blzr.engine.dsp.metal
  "One-shot hi-hat and cymbal waveforms, in the manner of drum machines that
   play them from a 6-bit memory.

   Struck metal has hundreds of inharmonic resonances, and each of them trembles
   like a narrow band of noise instead of ringing as a steady sine. So every
   resonance here is a resonator driven by noise: the strongest at measured
   frequencies, the rest at random ones. The random numbers have a fixed seed,
   so every hit is the same waveform. No sample of a recording is used."
  (:require [blzr.engine.dsp.metal-shapes :refer [shapes]]))

(def names (vec (keys shapes)))

(def ^:private resonance-spacing 40)

(defn- uniform-stream
  "Park-Miller generator as a function returning the next number in (0, 1).
   Its products stay below 2^53, so the JVM and JavaScript agree."
  [seed]
  (let [state (volatile! seed)]
    (fn [] (/ (double (vswap! state #(mod (* 16807 %) 2147483647))) 2147483647.0))))

(defn- white-noise [uniform frames]
  (let [out (double-array frames)]
    (dotimes [i frames]
      (aset out i (double (* (Math/sqrt 3) (dec (* 2 (uniform)))))))
    out))

(defn- add-resonance!
  "Adds noise through a two-pole resonator of `width` Hz to `out`. It starts in
   its steady state, with an RMS of `level`."
  [^doubles out ^doubles noise {:keys [offset frequency phase level width clock]}]
  (let [frames (alength out)
        radius (Math/exp (/ (* -1 Math/PI width) clock))
        step   (/ (* 2 Math/PI frequency) clock)
        a1     (double (* 2 radius (Math/cos step)))
        a2     (double (- (* radius radius)))
        drive  (double (* level (Math/sqrt (/ (* (+ 1 a2) (- (* (- 1 a2) (- 1 a2)) (* a1 a1)))
                                              (- 1 a2)))))
        start  (* level (Math/sqrt 2))]
    (loop [i 0
           at (long offset)
           y1 (double (* start (Math/cos phase)))
           y2 (double (* start (Math/cos (- phase step))))]
      (when (< i frames)
        (let [y    (+ (* drive (aget noise at)) (* a1 y1) (* a2 y2))
              next (inc at)]
          (aset out i (+ (aget out i) y))
          (recur (inc i) (if (== next frames) 0 next) y y1))))
    out))

(defn- bandpass [^doubles in lo hi clock]
  (let [centre (Math/sqrt (* lo hi))
        q      (* 0.8 (/ centre (- hi lo)))
        step   (/ (* 2 Math/PI centre) clock)
        alpha  (/ (Math/sin step) 2 q)
        b0     (double (/ alpha (inc alpha)))
        a1     (double (/ (* 2 (Math/cos step)) (inc alpha)))
        a2     (double (/ (dec alpha) (inc alpha)))
        out    (double-array (alength in))]
    (loop [i 0 x1 0.0 x2 0.0 y1 0.0 y2 0.0]
      (when (< i (alength in))
        (let [x (aget in i)
              y (+ (* b0 (- x x2)) (* a1 y1) (* a2 y2))]
          (aset out i y)
          (recur (inc i) x x1 y y1))))
    out))

(defn- rms [^doubles in]
  (Math/sqrt (/ (areduce in i sum 0.0 (+ sum (* (aget in i) (aget in i)))) (alength in))))

(defn- rotated [^doubles in offset]
  (let [frames (alength in)
        out    (double-array frames)]
    (dotimes [i frames]
      (aset out i (aget in (rem (+ i (long offset)) frames))))
    out))

(defn- crowd
  "The unnamed resonances of a band and its noise floor, with an RMS of 1."
  [uniform noise lo hi {:keys [frames clock width floor]}]
  (let [cells  (max 1 (Math/round (/ (- hi lo) (double resonance-spacing))))
        offset #(long (* frames (uniform)))
        plain  (-> (rotated noise (offset)) (bandpass lo hi clock) (bandpass lo hi clock))
        resonances (mapv (fn [cell]
                           (let [frequency (+ lo (* (- hi lo) (/ (+ cell (uniform)) cells)))
                                 power     (- (Math/log (uniform)))]
                             {:frequency frequency
                              :power     power
                              :offset    (offset)
                              :phase     (* 2 Math/PI (uniform))}))
                         (range cells))
        share  (/ (- 1 floor) (transduce (map :power) + resonances))
        scale  (double (/ (Math/sqrt floor) (rms plain)))
        out    (double-array frames)]
    (dotimes [i frames]
      (aset out i (* scale (aget ^doubles plain i))))
    (doseq [{:keys [power] :as resonance} resonances]
      (add-resonance! out noise (assoc resonance :width width :clock clock
                                       :level (Math/sqrt (* share power)))))
    out))

(defn- level-curve
  "Gain per sample: straight lines in dB through `levels` at `times` (ms),
   falling by a further `tilt` dB per second. The last level stays."
  [times levels tilt {:keys [frames clock]}]
  (let [out    (double-array frames)
        ms     (/ 1000.0 clock)
        times  (conj (vec times) (+ (peek times) (* ms frames)))
        levels (conj (vec levels) (last levels))]
    (doseq [[start end from to] (map vector times (rest times) levels (rest levels))
            :let [db-per-ms (- (/ (- to from) (double (- end start))) (* 0.001 tilt))
                  first-i   (long (Math/ceil (/ start ms)))
                  stop      (long (min frames (inc (long (/ end ms)))))
                  ratio     (double (Math/pow 10 (/ (* ms db-per-ms) 20)))]]
      (loop [i    first-i
             gain (double (Math/pow 10 (/ (+ from (* -0.001 tilt start)
                                             (* db-per-ms (- (* ms first-i) start)))
                                          20)))]
        (when (< i stop)
          (aset out i gain)
          (recur (inc i) (* gain ratio)))))
    out))

(defn- mix!
  "Adds `part` at the level of `curve` to `sum`, and its power to `power`."
  [^doubles sum ^doubles power ^doubles part ^doubles curve]
  (dotimes [i (alength sum)]
    (let [gain (aget curve i)]
      (aset sum i (+ (aget sum i) (* gain (aget part i))))
      (aset power i (+ (aget power i) (* gain gain))))))

(def ^:private headroom
  "Peak over RMS kept before the 6-bit converter clips."
  3.5)

(defn- six-bit [x]
  (/ (Math/floor (+ 0.5 (* 31.5 (max -1.0 (min 1.0 x))))) 31.5))

(defn- memory
  "What the waveform memory of `shape` holds, expanded to its natural decay."
  [{:keys [seed clock frames width times overall edges bands lines] :as shape}]
  (let [uniform (uniform-stream seed)
        noise   (white-noise uniform frames)
        sum     (double-array frames)
        power   (double-array frames)]
    (doseq [[lo hi levels] (map vector edges (rest edges) bands)]
      (mix! sum power (crowd uniform noise lo hi shape) (level-curve times levels 0 shape)))
    (doseq [[frequency level tilt] lines
            :let [offset (long (* frames (uniform)))
                  phase  (* 2 Math/PI (uniform))]]
      (mix! sum power
            (add-resonance! (double-array frames) noise
                            {:offset offset :phase phase :frequency frequency
                             :level 1 :width width :clock clock})
            (level-curve times (map #(+ level %) overall) tilt shape)))
    (dotimes [i frames]
      (let [full-scale (* headroom (Math/sqrt (aget power i)))]
        (aset sum i (double (* full-scale (six-bit (/ (aget sum i) full-scale)))))))
    sum))

(defn- held
  "Every sample twice, like the converter that holds its output until the next
   clock. That keeps the images above half the clock rate, as on the original."
  [^doubles in]
  (let [out (double-array (* 2 (alength in)))]
    (dotimes [i (alength out)]
      (aset out i (aget in (quot i 2))))
    out))

(defn waveform
  "One hit as `{:sample-rate hz :samples doubles}` within ±1, or nil for an
   unknown name."
  [shape-name]
  (when-let [{:keys [clock] :as shape} (get shapes shape-name)]
    {:sample-rate (* 2 clock)
     :samples     (held (memory shape))}))
