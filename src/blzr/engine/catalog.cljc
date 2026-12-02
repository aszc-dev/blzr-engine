(ns blzr.engine.catalog
  "Single source of truth for blzr nodes: generated Web Audio spec data merged
   with human overrides and custom (worklet, MIDI) node definitions."
  #?(:cljs (:require-macros [blzr.engine.catalog :refer [compiled-catalog]]))
  (:require [blzr.engine.midi.specs :as midi]
            #?(:clj [clojure.edn :as edn])
            #?(:clj [clojure.java.io :as io])))

(def ^:private f32-bound 1e38)

(def category-order
  [:source :effect :routing :midi :output])

(def category-labels
  {:source  "Sources"
   :effect  "Effects"
   :routing "Routing & Math"
   :midi    "MIDI"
   :output  "Output & Analysis"})

(def web-audio-overrides
  {:osc {:interface "OscillatorNode"
         :name "Oscillator"
         :category :source
         :capability "Generates periodic waveforms for synthesis and modulation."
         :members {:frequency {:label "Freq" :min 0 :scale :log}
                   :detune    {:label "Detune" :min -4800 :max 4800}
                   :type      {:label "Wave" :enum ["sine" "square" "sawtooth" "triangle" "glottal"]}}}

   :amp {:interface "GainNode"
         :name "Gain / VCA"
         :category :effect
         :capability "Controls signal amplitude and acts as a VCA stage for mixing, dynamics, and modulation targets."
         :members {:gain {:label "Level" :min 0 :max 10}}}

   :flt {:interface "BiquadFilterNode"
         :name "Filter"
         :category :effect
         :capability "Shapes frequency content with resonant lowpass, highpass, bandpass, shelving, peaking, notch, and allpass modes."
         :members {:frequency {:label "Cutoff" :scale :log}
                   :Q         {:label "Resonance" :min 0.0001 :max 1000 :scale :log}
                   :detune    {:label "Detune" :min -4800 :max 4800}
                   :gain      {:label "Gain (dB)" :min -40 :max 40}
                   :type      {:label "Type"}}}

   :dly {:interface "DelayNode"
         :name "Delay"
         :category :effect
         :capability "Delays the incoming signal in time for echo, slapback, rhythmic repeats, and feedback networks."
         :members {:delayTime    {:label "Time (s)" :default 0.3 :max 5.0}
                   :maxDelayTime {:default 5.0 :min 0.01 :max 10.0}}}

   :comp {:interface "DynamicsCompressorNode"
          :name "Compressor"
          :category :effect
          :capability "Reduces dynamic range by applying threshold-based compression with attack/release shaping."
          :members {:threshold {:label "Thresh"}
                    :knee      {:label "Knee"}
                    :ratio     {:label "Ratio"}
                    :attack    {:label "Attack"}
                    :release   {:label "Release"}}}

   :panner {:interface "StereoPannerNode"
            :name "Stereo Panner"
            :category :effect
            :capability "Positions a stereo signal across the left-right panorama."
            :members {:pan {:label "Pan"}}}

   :scope {:interface "AnalyserNode"
           :name "Oscilloscope"
           :category :output
           :capability "Analyzes incoming signal data for oscilloscope and spectrum visualization."}

   :const {:interface "ConstantSourceNode"
           :name "Constant"
           :category :source
           :capability "Generates a steady control or audio-rate value for modulation, biasing, and offsets."
           :members {:offset {:label "Value" :min -1000 :max 1000}}}

   :dist {:interface "WaveShaperNode"
          :name "Distortion"
          :category :effect
          :capability "Applies non-linear waveshaping to add harmonic saturation, distortion, and timbral color."
          :members {:curve      {:label "Curve" :presets ["soft" "hard" "fuzz" "clean"] :default "soft"}
                    :oversample {:label "Oversample"}}}

   :reverb {:interface "ConvolverNode"
            :name "Reverb"
            :category :effect
            :capability "Applies convolution reverb using generated impulse responses."
            :members {:normalize {:label "Normalize" :default true}
                      :buffer    {:label "Impulse Response" :as :ir
                                  :presets ["hall" "room" "plate" "spring"] :default "room"}}}

   :sampler {:interface "AudioBufferSourceNode"
             :name "Sampler"
             :category :source
             :capability "Plays buffer-based sampled audio with transport and pitch controls."
             :members {:playbackRate {:label "Speed" :min 0.01 :max 10 :step 0.01}
                       :detune       {:label "Detune" :min -4800 :max 4800 :step 1}
                       :loop         {:label "Loop"}}}

   :mic {:interface "MediaStreamAudioSourceNode"
         :name "Microphone"
         :category :source
         :capability "Captures live audio from the system microphone input."}

   :split {:interface "ChannelSplitterNode"
           :name "Ch. Splitter"
           :category :routing
           :capability "Splits a multichannel stream into separate channel outputs."
           :outputs [:left :right]
           :members {:numberOfOutputs {:default 2 :min 1 :max 32}}}

   :merge {:interface "ChannelMergerNode"
           :name "Ch. Merger"
           :category :routing
           :capability "Combines separate channel inputs into a single multichannel stream."
           :inputs [:left :right]
           :members {:numberOfInputs {:default 2 :min 1 :max 32}}}

   :out {:interface "AudioDestinationNode"
         :name "Output"
         :category :output
         :capability "Final audio destination routing signal to the speakers."
         :outputs []}})

(defn- midi-spec->custom [spec capability]
  {:name (:name spec)
   :category :midi
   :capability capability
   :inputs (:inputs spec)
   :outputs (:outputs spec)
   :cv-outputs (:cv-outputs spec)
   :members (mapv (fn [[k p]]
                    (cond-> {:name k
                             :kind :attribute
                             :widget (:type p)
                             :label (:label p)
                             :default (:default p)}
                      (:options p) (assoc :enum (:options p))
                      (:min p)     (assoc :min (:min p))
                      (:max p)     (assoc :max (:max p))
                      (:step p)    (assoc :step (:step p))))
                  (:params spec))})

(def custom-nodes
  {:mul {:name "Multiply (*)"
         :category :routing
         :capability "Multiplies two signals for ring modulation, VCA scaling, and CV attenuation."
         :worklet-name "mul-processor"
         :inputs [:a]
         :outputs [:result]
         :members [{:name :b :kind :attribute :widget :param :default 1 :label "Mod B"}]}

   :add {:name "Add (+)"
         :category :routing
         :capability "Adds two signals for mixing, offset biasing, and modulation summing."
         :worklet-name "add-processor"
         :inputs [:a]
         :outputs [:result]
         :members [{:name :b :kind :attribute :widget :param :default 0 :label "Offset B"}]}

   :env {:name "Envelope Follower"
         :category :routing
         :capability "Rectifies and smooths an audio signal into a control-rate envelope for driving CV targets."
         :worklet-name "env-follow-processor"
         :inputs [:audio-in]
         :outputs [:audio-out]
         :members [{:name :attack :kind :attribute :widget :param
                    :default 0.005 :min 0.0001 :max 1 :step 0.0001 :label "Attack" :scale :log}
                   {:name :release :kind :attribute :widget :param
                    :default 0.050 :min 0.0001 :max 5 :step 0.0001 :label "Release" :scale :log}]}

   :granular {:name "Granular"
              :category :source
              :capability "Synthesizes textures by scrubbing and spraying overlapping audio grains."
              :worklet-name "granular-processor"
              :inputs []
              :outputs [:audio-out]
              :members [{:name :density :kind :attribute :widget :param :default 20 :min 0 :max 200 :label "Density" :scale :log}
                        {:name :scan :kind :attribute :widget :param :default 0 :min 0 :max 1 :label "Scan"}
                        {:name :grainMs :kind :attribute :widget :param :default 80 :min 5 :max 500 :label "Grain (ms)"}
                        {:name :scanSpray :kind :attribute :widget :param :default 0 :min 0 :max 2 :label "Scan Spray"}
                        {:name :panSpray :kind :attribute :widget :param :default 0 :min 0 :max 1 :label "Pan Spray"}]}

   :noise {:name "Noise"
           :category :source
           :capability "Generates white, pink, or brown noise for percussion, textures, and modulation."
           :worklet-name "noise-processor"
           :inputs []
           :outputs [:audio-out]
           :members [{:name :type :kind :attribute :widget :enum
                      :enum ["white" "pink" "brown"] :default "white" :label "Color"}]}

   :midi (midi-spec->custom (:midi midi/midi-node-specs)
                            "Converts incoming MIDI notes into pitch, gate, velocity, and pitch-bend CV signals.")

   :midi-cc (midi-spec->custom (:midi-cc midi/midi-node-specs)
                               "Converts a MIDI Control Change stream into a normalized CV signal.")})

(defn- shipped? [m]
  (or (not (contains? m :support))
      (boolean (seq (:support m)))))

(defn- merge-member [m override]
  (if-not override
    m
    (cond-> (merge m override)
      (and (contains? override :min) (contains? m :min)) (assoc :spec-min (:min m))
      (and (contains? override :max) (contains? m :max)) (assoc :spec-max (:max m)))))

(defn- default-ports [n port-kw]
  (if (and (number? n) (pos? n)) [port-kw] []))

(defn- member->param [{:keys [name widget label default min max enum presets scale step as]}]
  (let [param-type (cond
                     (= :param widget)           :audio-param
                     (or enum (seq presets))     :enum
                     (= :bool widget)            :bool
                     (= :number widget)          :number)]
    (when (and label param-type)
      [(or as name)
       (cond-> {:label label :type param-type}
         (some? default)       (assoc :default default)
         (some? min)           (assoc :min min)
         (some? max)           (assoc :max max)
         (or enum presets)     (assoc :options (or enum presets))
         scale                 (assoc :scale scale)
         step                  (assoc :step step))])))

(defn- derive-params [members]
  (into {} (keep member->param) members))

(defn derive-node
  "Derives one catalog node by merging an override onto its Web Audio spec
   interface (when `:interface` is set) or normalizing a custom node."
  [model node-key spec]
  (if-let [iface (:interface spec)]
    (let [raw (get-in model [:nodes iface])]
      (when-not raw
        (throw (ex-info (str "Unknown Web Audio interface: " iface)
                        {:node node-key :interface iface})))
      (let [overrides (:members spec)
            members (->> (:members raw)
                         (filter shipped?)
                         (mapv (fn [m] (merge-member m (get overrides (:name m))))))
            io (:io raw)]
        {:key        node-key
         :name       (:name spec)
         :category   (:category spec)
         :interface  iface
         :capability (:capability spec)
         :io         io
         :support    (:support raw)
         :inputs     (if (contains? spec :inputs) (:inputs spec) (default-ports (:noi io) :audio-in))
         :outputs    (if (contains? spec :outputs) (:outputs spec) (default-ports (:noo io) :audio-out))
         :members    members
         :params     (derive-params members)}))
    (let [members (vec (:members spec))]
      (cond-> {:key        node-key
               :name       (:name spec)
               :category   (:category spec)
               :interface  nil
               :capability (:capability spec)
               :inputs     (vec (:inputs spec))
               :outputs    (vec (:outputs spec))
               :members    members
               :params     (derive-params members)}
        (:worklet-name spec) (assoc :worklet-name (:worklet-name spec))
        (:cv-outputs spec)   (assoc :cv-outputs (:cv-outputs spec))))))

(defn derive-catalog
  "Builds the complete node catalog map `{node-key node-entry}`."
  [model overrides custom]
  (into (sorted-map)
        (map (fn [[k spec]] [k (derive-node model k spec)]))
        (merge overrides custom)))

(defn- unbounded-float? [v]
  (and (number? v) (>= (abs v) f32-bound)))

(defn needs-ui-range
  "Lists `[node-key member-name]` for every AudioParam whose effective min or
   max is still at ±FLT_MAX and has not been narrowed by an override."
  [catalog]
  (vec (for [[k {:keys [members]}] catalog
             {:keys [name widget min max]} members
             :when (and (= :param widget)
                        (or (unbounded-float? min) (unbounded-float? max)))]
         [k name])))

#?(:clj
   (defn read-webaudio-model
     "Reads the generated Web Audio spec model from classpath resources."
     []
     (edn/read-string (slurp (io/resource "blzr/engine/webaudio.edn")))))

#?(:clj
   (defmacro compiled-catalog []
     (list 'quote (derive-catalog (read-webaudio-model) web-audio-overrides custom-nodes))))

(def nodes
  #?(:clj  (derive-catalog (read-webaudio-model) web-audio-overrides custom-nodes)
     :cljs (compiled-catalog)))

(defn node
  "Returns the catalog entry for `node-key`, or nil."
  [node-key]
  (get nodes node-key))

(defn node-category
  "Category keyword for `node-key`, defaulting to `:routing`."
  [node-key]
  (get-in nodes [node-key :category] :routing))

(defn node-name
  "Display label for `node-key`, falling back to its keyword name."
  [node-key]
  (get-in nodes [node-key :name] (name node-key)))
