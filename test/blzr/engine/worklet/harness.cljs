(ns blzr.engine.worklet.harness
  "Runs AudioWorklet processor sources outside an AudioWorkletGlobalScope, so
   a processor renders in plain Node in milliseconds. The stand-ins follow the
   Web Audio spec where the processors can observe it: 128-frame render
   quanta, zeroed outputs, an empty array for an unconnected input, parameter
   arrays of length 1 when constant over a quantum, values clamped to the
   descriptor range, and k-rate parameters read once per quantum.
   `blzr.engine.worklet.shim-test` checks one render against Chrome.")

(def quantum 128)

(def ^:private processor-base
  ((js/Function.
    "return class AudioWorkletProcessor {
       constructor() { this.port = { onmessage: null, postMessage() {} }; }
     };")))

(defn- seeded-random
  "mulberry32: a deterministic stand-in for Math.random."
  [seed]
  (let [state (atom (bit-or seed 0))]
    (fn []
      (let [s (swap! state #(bit-or (+ % 0x6D2B79F5) 0))
            t (js/Math.imul (bit-xor s (unsigned-bit-shift-right s 15)) (bit-or s 1))
            t (bit-xor t (+ t (js/Math.imul (bit-xor t (unsigned-bit-shift-right t 7)) (bit-or t 61))))]
        (/ (unsigned-bit-shift-right (bit-xor t (unsigned-bit-shift-right t 14)) 0)
           4294967296)))))

(defn- seeded-math [seed]
  (doto (js/Object.create js/Math)
    (aset "random" (seeded-random seed))))

(defn load-processor
  "Evaluates processor `source` with worklet globals bound to `sample-rate`
   and a `Math.random` seeded by `seed`. Returns {:name :class}."
  [source {:keys [sample-rate seed] :or {seed 1}}]
  (let [registered (atom nil)
        f (js/Function. "AudioWorkletProcessor" "registerProcessor" "sampleRate" "Math" source)]
    (f processor-base
       (fn [proc-name cls] (reset! registered {:name proc-name :class cls}))
       sample-rate
       (if (.includes source "Math.random") (seeded-math seed) js/Math))
    @registered))

(defn descriptors
  "The processor's parameterDescriptors as maps keyed by parameter keyword."
  [proc-class]
  (into {}
        (for [d (or (.-parameterDescriptors ^js proc-class) #js [])]
          [(keyword (.-name d))
           {:default (or (.-defaultValue d) 0)
            :min (or (.-minValue d) (- 3.4028235e38))
            :max (or (.-maxValue d) 3.4028235e38)
            :rate (or (.-automationRate d) "a-rate")}])))

(defn- param-array
  "The array a processor sees for one quantum: one clamped value when the
   parameter is constant or k-rate, otherwise `quantum` clamped values."
  [value {:keys [min max rate]} start]
  (let [clamp #(js/Math.min max (js/Math.max min %))]
    (if (number? value)
      (js/Float32Array.of (clamp value))
      (if (= rate "k-rate")
        (js/Float32Array.of (clamp (aget value start)))
        (let [out (js/Float32Array. quantum)]
          (dotimes [i quantum] (aset out i (clamp (aget value (+ start i)))))
          out)))))

(defn- padded
  "`a` extended to `n` samples with `fill`."
  [^js a n fill]
  (if (>= (.-length a) n)
    a
    (doto (js/Float32Array. n)
      (.fill fill)
      (.set a))))

(defn render
  "Renders `frames` frames, rounded up to whole quanta, through a new instance
   of `proc-class`. `inputs` is a vector with one entry per processor input:
   nil for unconnected, else a vector of channel Float32Arrays, continued with
   silence past their end. `params` maps parameter keywords to a number or a
   Float32Array, which holds its last value past its end; absent ones take
   their default. `messages` are delivered to the
   port before the first quantum. From frame `disconnect-at`, rounded down to
   a quantum, every input has no channels, as an unplugged one. `on-post`
   receives what the processor posts to its port. Returns a vector of
   outputs, each a vector of channel Float32Arrays."
  [proc-class {:keys [frames inputs params options messages output-channels disconnect-at on-post]
               :or {output-channels [1]}}]
  (let [n (* quantum (js/Math.ceil (/ frames quantum)))
        descs (descriptors proc-class)
        proc (new proc-class (clj->js (merge {:numberOfInputs (count inputs)
                                              :numberOfOutputs (count output-channels)
                                              :outputChannelCount output-channels}
                                             (when options {:processorOptions options}))))
        inputs (mapv (fn [chs] (mapv #(padded % n 0) chs)) inputs)
        params (update-vals params #(if (number? %) % (padded % n (aget % (dec (.-length %))))))
        out (mapv (fn [c] (vec (repeatedly c #(js/Float32Array. n)))) output-channels)]
    (when on-post (set! (.. proc -port -postMessage) on-post))
    (doseq [m messages]
      (when-let [handler (.. proc -port -onmessage)]
        (handler #js {:data (clj->js m)})))
    (doseq [start (range 0 n quantum)]
      (let [view #(.subarray % start (+ start quantum))
            unplugged? (and disconnect-at (>= start (* quantum (quot disconnect-at quantum))))
            in-js (into-array (for [chs inputs]
                                (into-array (if unplugged? [] (map view chs)))))
            out-js (into-array (for [chs out]
                                 (into-array (map view chs))))
            param-js (js-obj)]
        (doseq [[k d] descs]
          (aset param-js (name k) (param-array (get params k (:default d)) d start)))
        (.process proc in-js out-js param-js)))
    out))

(defn signal
  "A mono Float32Array of `frames` samples. Kinds: :silence, :impulse, :dc,
   :sine, :square (full-scale), :noise (uniform, seeded)."
  [{:keys [kind amplitude frequency sample-rate seed] :or {amplitude 1 seed 1}} frames]
  (let [out (js/Float32Array. frames)
        rnd (seeded-random seed)
        phase #(/ (* 2 js/Math.PI frequency %) sample-rate)]
    (dotimes [i frames]
      (aset out i
            (case kind
              :silence 0
              :impulse (if (zero? i) amplitude 0)
              :dc amplitude
              :sine (* amplitude (js/Math.sin (phase i)))
              :square (if (neg? (js/Math.sin (phase i))) -1 1)
              :noise (* amplitude (dec (* 2 (rnd)))))))
    out))

(defn- reduce-range [f init ^js a from]
  (loop [i from acc init]
    (if (< i (.-length a)) (recur (inc i) (f acc (aget a i) i)) acc)))

(defn peak [a & [from]]
  (reduce-range (fn [m x _] (js/Math.max m (js/Math.abs x))) 0 a (or from 0)))

(defn finite? [a]
  (reduce-range (fn [ok x _] (and ok (js/isFinite x))) true a 0))

(defn mean [a & [from]]
  (let [from (or from 0)]
    (/ (reduce-range (fn [s x _] (+ s x)) 0 a from) (max 1 (- (.-length a) from)))))

(defn rms [a & [from]]
  (let [from (or from 0)]
    (js/Math.sqrt (/ (reduce-range (fn [s x _] (+ s (* x x))) 0 a from)
                     (max 1 (- (.-length a) from))))))

(defn max-step
  "Largest sample-to-sample change in `a` over [from, to)."
  [^js a from to]
  (loop [i (max 1 from) m 0]
    (if (< i (min to (.-length a)))
      (recur (inc i) (js/Math.max m (js/Math.abs (- (aget a i) (aget a (dec i))))))
      m)))

(defn magnitude-db
  "Level in dB of the component of `a` at `frequency` (one DFT bin), relative
   to a unit impulse. For an impulse response, the filter's gain there."
  [^js a frequency sample-rate]
  (let [w (/ (* 2 js/Math.PI frequency) sample-rate)]
    (loop [i 0 re 0 im 0]
      (if (< i (.-length a))
        (let [x (aget a i)]
          (recur (inc i) (+ re (* x (js/Math.cos (* w i)))) (- im (* x (js/Math.sin (* w i))))))
        (* 10 (js/Math.log10 (+ (* re re) (* im im))))))))

(defn crossing-frequency
  "Frequency of `a` from its rising zero crossings over [from, end), or nil
   when it crosses fewer than three times."
  [^js a from sample-rate]
  (let [ups (filterv #(and (<= (aget a (dec %)) 0) (> (aget a %) 0))
                     (range (max 1 from) (.-length a)))]
    (when (>= (count ups) 3)
      (/ (* (dec (count ups)) sample-rate) (- (peek ups) (first ups))))))

(defn- fft!
  "In-place radix-2 FFT of `re` and `im`, whose length is a power of two."
  [^js re ^js im]
  (let [n (.-length re)]
    (loop [i 1 j 0]
      (when (< i n)
        (let [j (loop [bit (bit-shift-right n 1) j j]
                  (if (pos? (bit-and j bit)) (recur (bit-shift-right bit 1) (bit-xor j bit)) (bit-xor j bit)))]
          (when (< i j)
            (let [t (aget re i)] (aset re i (aget re j)) (aset re j t))
            (let [t (aget im i)] (aset im i (aget im j)) (aset im j t)))
          (recur (inc i) j))))
    (loop [len 2]
      (when (<= len n)
        (let [half (bit-shift-right len 1)
              angle (/ (* -2 js/Math.PI) len)]
          (dotimes [k half]
            (let [c (js/Math.cos (* angle k))
                  s (js/Math.sin (* angle k))]
              (loop [i 0]
                (when (< i n)
                  (let [a (+ i k) b (+ a half)
                        tr (- (* c (aget re b)) (* s (aget im b)))
                        ti (+ (* s (aget re b)) (* c (aget im b)))]
                    (aset re b (- (aget re a) tr))
                    (aset im b (- (aget im a) ti))
                    (aset re a (+ (aget re a) tr))
                    (aset im a (+ (aget im a) ti))
                    (recur (+ i len)))))))
          (recur (* 2 len)))))))

(defn power-spectrum
  "Welch estimate of the power spectrum of `a`: Hann-windowed segments of
   `size` samples (a power of two), half overlapping. Bin k is k·sr/size."
  [^js a size]
  (let [out (js/Float64Array. (quot size 2))
        window (js/Float64Array. size)
        re (js/Float64Array. size)
        im (js/Float64Array. size)]
    (dotimes [i size] (aset window i (- 0.5 (* 0.5 (js/Math.cos (/ (* 2 js/Math.PI i) size))))))
    (doseq [start (range 0 (inc (- (.-length a) size)) (quot size 2))]
      (dotimes [i size]
        (aset re i (* (aget window i) (aget a (+ start i))))
        (aset im i 0))
      (fft! re im)
      (dotimes [k (quot size 2)]
        (aset out k (+ (aget out k) (* (aget re k) (aget re k)) (* (aget im k) (aget im k))))))
    out))

(defn band-power-db
  "Mean power in dB of the bins of `spectrum` between `lo` and `hi` Hz."
  [^js spectrum size sample-rate lo hi]
  (let [from (js/Math.ceil (/ (* lo size) sample-rate))
        to (js/Math.floor (/ (* hi size) sample-rate))]
    (* 10 (js/Math.log10 (/ (reduce + (map #(aget spectrum %) (range from (inc to))))
                            (inc (- to from)))))))
