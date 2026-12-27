(ns blzr.engine.catalog
  "Single source of truth for blzr nodes: generated Web Audio spec data merged
   with human overrides and custom (worklet, MIDI) node definitions, plus pure
   derivations for the node shell face, handles, rail geometry and legacy specs."
  #?(:cljs (:require-macros [blzr.engine.catalog :refer [compiled-catalog]]))
  (:require [blzr.engine.dsp.metal :as metal]
            [blzr.engine.events :as events]
            [blzr.engine.midi.controllers :as controllers]
            [blzr.engine.midi.specs :as midi]
            #?(:clj [clojure.edn :as edn])
            #?(:clj [clojure.java.io :as io])
            [clojure.string :as str]))

(def ^:private f32-bound 1e38)

(def cell-size 192)
(def header-height 24)
(def row-height 16)
(def footer-height 8)
(def bank-threshold 24)
(def default-hit-size 16.0)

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
         :capability "Periodic waveform: sine, square, sawtooth, triangle, or a custom wave from partial amplitudes."
         :visual {:kind :partials :rows 3}
         :members {:frequency    {:label "Freq" :min 0 :scale :log}
                   :detune       {:label "Detune" :min -4800 :max 4800}
                   :type         {:label "Wave" :enum ["sine" "square" "sawtooth" "triangle" "custom"]}
                   :periodicWave {:hidden? true}}}

   :amp {:interface "GainNode"
         :name "Gain"
         :category :effect
         :capability "Multiplies the input by Level."
         :visual {:kind :cycle :rows 3}
         :members {:gain {:label "Level" :min 0 :max 10}}}

   :flt {:interface "BiquadFilterNode"
         :name "Filter"
         :category :effect
         :capability "Second-order filter: lowpass, highpass, bandpass, lowshelf, highshelf, peaking, notch or allpass."
         :visual {:kind :response :rows 3}
         :members {:frequency {:label "Cutoff" :scale :log}
                   :Q         {:label "Resonance" :min -24 :max 1000 :scale :log}
                   :detune    {:label "Detune" :min -4800 :max 4800}
                   :gain      {:label "Gain (dB)" :min -40 :max 40}
                   :type      {:label "Type"}}}

   :dly {:interface "DelayNode"
         :name "Delay"
         :category :effect
         :capability "Delays the input by Time, up to Max Time (set at creation, at most 10 s)."
         :visual {:kind :impulse :rows 3}
         :create-args [5.0]
         :members {:delayTime    {:label "Time (s)" :default 0.3}
                   :maxDelayTime {:label "Max Time" :default 5.0 :min 0.01 :max 10.0}}}

   :comp {:interface "DynamicsCompressorNode"
          :name "Compressor"
          :category :effect
          :capability "Dynamics compressor with threshold, knee, ratio, attack and release; shows gain reduction."
          :visual {:kind :reduction :rows 3}
          :members {:threshold {:label "Thresh"}
                    :knee      {:label "Knee"}
                    :ratio     {:label "Ratio"}
                    :attack    {:label "Attack"}
                    :release   {:label "Release"}}}

   :panner {:interface "StereoPannerNode"
            :name "Stereo Panner"
            :category :effect
            :capability "Equal-power stereo panner."
            :visual {:kind :pan-law :rows 3}
            :members {:pan {:label "Pan"}}}

   :scope {:interface "AnalyserNode"
           :name "Oscilloscope"
           :category :output
           :capability "Passes the input through and displays its waveform and spectrum."
           :visual {:kind :scope :rows 4}
           :inputs [:audio-in]
           :members {:fftSize               {:label "FFT"}
                     :minDecibels           {:label "Min dB"}
                     :maxDecibels           {:label "Max dB"}
                     :smoothingTimeConstant {:label "Smooth"}}}

   :const {:interface "ConstantSourceNode"
           :name "Constant"
           :category :source
           :capability "Outputs a constant value."
           :members {:offset {:label "Value" :min :-nyquist :max :nyquist :scale :log}}}

   :dist {:interface "WaveShaperNode"
          :name "Distortion"
          :category :effect
          :capability "Waveshaper with preset curves and optional oversampling."
          :visual {:kind :transfer :rows 3}
          :members {:curve      {:label "Curve" :presets ["soft" "hard" "fuzz" "clean" "soft-limit"] :default "soft"}
                    :oversample {:label "Oversamp"}}}

   :reverb {:interface "ConvolverNode"
            :name "Reverb"
            :category :effect
            :capability "Convolution reverb with generated impulse responses."
            :visual {:kind :impulse-response :rows 3}
            :members {:normalize            {:label "Normalize" :default true}
                      :disableNormalization {:hidden? true}
                      :buffer               {:label "IR" :as :ir
                                             :presets ["hall" "room" "plate" "spring"] :default "room"}}}

   :sampler {:interface "AudioBufferSourceNode"
             :name "Sampler"
             :category :source
             :capability "Plays a loaded audio file or a built-in hi-hat or cymbal, with speed, detune, loop and trigger."
             :native-type nil
             :event-inputs {:trig :trigger}
             :visual {:kind :waveform :rows 3}
             :members {:buffer       {:label "Buffer" :presets metal/names}
                       :playbackRate {:label "Speed" :min 0.01 :max 10 :step 0.01}
                       :detune       {:label "Detune" :min -4800 :max 4800 :step 1}
                       :loop         {:label "Loop"}
                       :loopStart    {:label "Loop In" :default 0 :min 0 :max 1 :step 0.001
                                      :doc "Start of the loop as a fraction of the buffer's duration."}
                       :loopEnd      {:label "Loop Out" :default 1 :min 0 :max 1 :step 0.001
                                      :doc "End of the loop as a fraction of the buffer's duration. An end not after the start loops the whole buffer."}}}

   :in {:interface "MediaStreamAudioSourceNode"
        :name "Audio Input"
        :category :source
        :capability "Audio from a system input device."
        :native-type nil
        :members {:mediaStream {:label "Device"}}}

   :split {:interface "ChannelSplitterNode"
           :name "Ch. Splitter"
           :category :routing
           :capability "Splits a multichannel signal into one output per channel."
           :create-args [2]
           :outputs [:left :right]
           :output-indices {:left 0 :right 1}
           :members {:numberOfOutputs {:label "Outputs" :default 2 :min 1 :max 32 :step 1}}}

   :merge {:interface "ChannelMergerNode"
           :name "Ch. Merger"
           :category :routing
           :capability "Combines its inputs into one multichannel signal, one channel per input."
           :create-args [2]
           :inputs [:left :right]
           :input-indices {:left 0 :right 1}
           :members {:numberOfInputs {:label "Inputs" :default 2 :min 1 :max 32 :step 1}}}

   :out {:interface "AudioDestinationNode"
         :name "Output"
         :category :output
         :capability "Sends its input to the audio output device."
         :outputs []}

   :pan3d {:interface "PannerNode"
           :name "3D Panner"
           :category :effect
           :capability "Positions the input in 3D space: equal-power or HRTF panning, distance attenuation and directional cones."
           :cells 2
           :visual {:kind :source-map :rows 8}
           :face [:panningModel :distanceModel :refDistance :rolloffFactor]
           :members {:positionX      {:label "Pos X" :min -10 :max 10}
                     :positionY      {:label "Pos Y" :min -10 :max 10}
                     :positionZ      {:label "Pos Z" :min -10 :max 10}
                     :orientationX   {:label "Dir X" :min -1 :max 1}
                     :orientationY   {:label "Dir Y" :min -1 :max 1}
                     :orientationZ   {:label "Dir Z" :min -1 :max 1}
                     :panningModel   {:label "Model"}
                     :distanceModel  {:label "Distance"}
                     :refDistance    {:label "Ref Dist" :min 0.01 :max 100}
                     :maxDistance    {:label "Max Dist" :min 0.01 :max 10000}
                     :rolloffFactor  {:label "Rolloff" :min 0 :max 10}
                     :coneInnerAngle {:label "Cone In" :min 0 :max 360}
                     :coneOuterAngle {:label "Cone Out" :min 0 :max 360}
                     :coneOuterGain  {:label "Cone Gain" :min 0 :max 1}}}

   :iir {:interface "IIRFilterNode"
         :name "IIR Filter"
         :category :effect
         :capability "IIR filter defined by feedforward and feedback coefficients, set at creation."
         :visual {:kind :iir-response :rows 3}
         :members {:feedforward {:label "Feedfwd" :default [1.0]}
                   :feedback    {:label "Feedback" :default [1.0]}}}

   :media {:interface "MediaElementAudioSourceNode"
           :name "Media Element"
           :category :source
           :capability "Plays audio from a URL through an HTML media element."
           :members {:mediaElement {:label "Audio URL"}}
           :extra-members [{:name :playbackRate :label "Speed" :widget :number :type "double"
                            :default 1.0 :min 0.25 :max 4.0 :step 0.05
                            :doc "Playback speed multiplier of the media element."}
                           {:name :loop :label "Loop" :widget :bool :type "boolean" :default false
                            :doc "Restarts media playback automatically upon reaching the end."}
                           {:name :preservesPitch :label "Pitch" :widget :bool :type "boolean" :default true
                            :doc "Preserves audio pitch when changing playback speed."}]}

   :stream-out {:interface "MediaStreamAudioDestinationNode"
                :name "Stream Out"
                :category :output
                :capability "Sends its input to a MediaStream, for recording or WebRTC."}})

(defn- midi-spec->custom [spec capability]
  (cond-> {:name (:name spec)
           :category :midi
           :capability capability
           :inputs (:inputs spec)
           :outputs (:outputs spec)
           :cv-outputs (:cv-outputs spec)
           :handle-inference (:handle-inference spec)
           :members (mapv (fn [[k p]]
                            (cond-> {:name k
                                     :kind :attribute
                                     :widget (:type p)
                                     :label (:label p)
                                     :default (:default p)}
                              (:options p) (assoc :enum (:options p))
                              (:min p)     (assoc :min (:min p))
                              (:max p)     (assoc :max (:max p))
                              (:step p)    (assoc :step (:step p))
                              (:scale p)   (assoc :scale (:scale p))))
                          (:params spec))}
    (:output-labels spec) (assoc :output-labels (:output-labels spec))
    (:event-outputs spec) (assoc :event-outputs (:event-outputs spec))
    (:event-inputs spec)  (assoc :event-inputs (:event-inputs spec))))

;; The worklets declare `b` without bounds, so the AudioParam spans the float
;; range like a native one; :min/:max are only how far the bar reaches.
(def ^:private f32-max 3.4028235E38)
(def ^:private f32-min (- f32-max))

(def custom-nodes
  {:mul {:name "Multiply"
         :category :routing
         :capability "Multiplies two signals: a × b."
         :visual {:kind :cycle :rows 3}
         :worklet-name "mul-processor"
         :inputs [:a]
         :outputs [:result]
         :members [{:name :b :kind :attribute :widget :param :default 1 :label "Factor"
                    :min :-nyquist :max :nyquist :scale :log :spec-min f32-min :spec-max f32-max}]}

   :add {:name "Sum"
         :category :routing
         :capability "Adds two signals: a + b."
         :visual {:kind :cycle :rows 3}
         :worklet-name "add-processor"
         :inputs [:a]
         :outputs [:result]
         :members [{:name :b :kind :attribute :widget :param :default 0 :label "Offset"
                    :min :-nyquist :max :nyquist :scale :log :spec-min f32-min :spec-max f32-max}]}

   :env {:name "Envelope Follower"
         :category :routing
         :capability "Envelope follower: rectifies and smooths the input, with attack and release. A disconnected input releases to zero."
         :visual {:kind :follower :rows 3}
         :worklet-name "env-follow-processor"
         :inputs [:audio-in]
         :outputs [:audio-out]
         :members [{:name :attack :kind :attribute :widget :param
                    :default 0.005 :min 0.0001 :max 1 :step 0.0001 :label "Attack" :scale :log
                    :doc "Time constant of a rise, in seconds: the output covers 63 % of a step in this time, and 10–90 % in 2.2 times it."}
                   {:name :release :kind :attribute :widget :param
                    :default 0.050 :min 0.0001 :max 5 :step 0.0001 :label "Release" :scale :log
                    :doc "Time constant of a fall, in seconds: the output covers 63 % of a step in this time, and 10–90 % in 2.2 times it."}]}

   :hold {:name "Sample & Hold"
          :category :routing
          :capability "Samples the input on each rising edge of the trigger and holds it (sample), or follows the input while the trigger is high (track)."
          :visual {:kind :staircase :rows 3}
          :worklet-name "sample-hold-processor"
          :worklet-options {:numberOfInputs 2
                            :channelCount 1
                            :channelCountMode "explicit"}
          :processor-options [:mode]
          :inputs [:audio-in :trig]
          :input-indices {:audio-in 0 :trig 1}
          :outputs [:audio-out]
          :members [{:name :mode :kind :attribute :widget :enum
                     :enum ["sample" "track"] :default "sample" :label "Mode"
                     :doc "The trigger goes high at 0.5 and low below 0.25. Sample holds the input from each rising edge; track follows it while the trigger is high."}]}

   :slew {:name "Slew"
          :category :routing
          :capability "Slew limiter: smooths a signal with separate rise and fall times, without rectifying it. A disconnected input falls to zero."
          :visual {:kind :follower :rows 3}
          :worklet-name "slew-processor"
          :inputs [:audio-in]
          :outputs [:audio-out]
          :members [{:name :rise :kind :attribute :widget :param
                     :default 0.05 :min 0.0001 :max 10 :step 0.0001 :label "Rise" :scale :log
                     :doc "Time constant of a rise, in seconds: the output covers 63 % of a step in this time, and 10–90 % in 2.2 times it."}
                    {:name :fall :kind :attribute :widget :param
                     :default 0.05 :min 0.0001 :max 10 :step 0.0001 :label "Fall" :scale :log
                     :doc "Time constant of a fall, in seconds: the output covers 63 % of a step in this time, and 10–90 % in 2.2 times it."}]}

   :cmp {:name "Comparator"
         :category :routing
         :capability "Turns a signal into a gate (1 above the threshold, 0 below) and a trigger pulse on each rising edge."
         :visual {:kind :comparator :rows 3}
         :worklet-name "comparator-processor"
         :worklet-options {:numberOfOutputs 2
                           :outputChannelCount [1 1]}
         :inputs [:audio-in]
         :outputs [:gate :trig]
         :output-indices {:gate 0 :trig 1}
         :output-labels {:gate "Gate" :trig "Trig"}
         :members [{:name :threshold :kind :attribute :widget :param
                    :default 0.5 :min -1 :max 1 :step 0.001 :label "Threshold"
                    :spec-min f32-min :spec-max f32-max
                    :doc "Level the input is compared with. Connect a signal to move it; the slider reaches ±1."}
                   {:name :hysteresis :kind :attribute :widget :param
                    :default 0.01 :min 0 :max 1 :step 0.001 :label "Hyst"
                    :doc "Width of the band around the threshold: the gate rises above threshold + hysteresis/2 and falls below threshold − hysteresis/2."}
                   {:name :length :kind :attribute :widget :param
                    :default 10 :min 0 :max 1000 :step 0.0625 :label "Trig ms" :scale :log
                    :doc "Length of the trigger pulse in milliseconds, at least one sample. A new rising edge restarts it."}]}

   :adsr {:name "ADSR"
          :category :routing
          :capability "Attack, decay, sustain, release envelope driven by a gate, with a trigger input that restarts the attack."
          :visual {:kind :adsr :rows 3}
          :worklet-name "adsr-processor"
          :worklet-options {:numberOfInputs 2
                            :channelCount 1
                            :channelCountMode "explicit"}
          :processor-options [:shape]
          :inputs [:gate :trig]
          :input-indices {:gate 0 :trig 1}
          :input-labels {:gate "Gate" :trig "Trig"}
          :outputs [:audio-out]
          :members [{:name :attack :kind :attribute :widget :param
                     :default 0.01 :min 0.0005 :max 20 :label "Attack" :scale :log
                     :doc "Seconds from zero to full level."}
                    {:name :decay :kind :attribute :widget :param
                     :default 0.2 :min 0.0005 :max 30 :label "Decay" :scale :log
                     :doc "Seconds to fall from full level to the sustain level: all of it when linear, 95 % (analog) or 99 % (exp) otherwise."}
                    {:name :sustain :kind :attribute :widget :param
                     :default 0.7 :min 0 :max 1 :step 0.001 :label "Sustain" :scale :linear
                     :doc "Level held while the gate is high."}
                    {:name :release :kind :attribute :widget :param
                     :default 0.3 :min 0.0005 :max 30 :label "Release" :scale :log
                     :doc "Seconds to fall to zero once the gate drops, measured like Decay."}
                    {:name :shape :kind :attribute :widget :enum
                     :enum ["analog" "exp" "linear"] :default "analog" :label "Shape"}]}

   :mux {:name "Mux"
         :category :routing
         :capability "Selects or crossfades between four inputs."
         :worklet-name "mux-processor"
         :worklet-options {:numberOfInputs 4
                           :outputChannelCount [2]
                           :channelCount 2
                           :channelCountMode "explicit"}
         :processor-options [:mode]
         :inputs [:in0 :in1 :in2 :in3]
         :input-indices {:in0 0 :in1 1 :in2 2 :in3 3}
         :outputs [:audio-out]
         :members [{:name :select :kind :attribute :widget :param
                    :default 0 :min 0 :max 3 :step 0.001 :label "Select" :scale :linear
                    :doc "Input to play, counted from 0. Connect a signal to move it."}
                   {:name :mode :kind :attribute :widget :enum
                    :enum ["fade" "step"] :default "fade" :label "Mode"
                    :doc "Fade crossfades neighbouring inputs; step switches to the nearest one over 1 ms."}]}

   :vco {:name "VCO"
         :category :source
         :capability "Band-limited oscillator with saw, pulse, triangle, sine and PWM sawtooth outputs, pulse width, hard sync and through-zero linear FM."
         :worklet-name "vco-processor"
         :worklet-options {:numberOfInputs 2
                           :numberOfOutputs 5
                           :outputChannelCount [1 1 1 1 1]
                           :channelCount 1
                           :channelCountMode "explicit"}
         :inputs [:fm :sync]
         :input-indices {:fm 0 :sync 1}
         :input-labels {:fm "FM" :sync "Sync"}
         :outputs [:audio-out :pulse :tri :sine :pwm-saw]
         :output-indices {:audio-out 0 :pulse 1 :tri 2 :sine 3 :pwm-saw 4}
         :output-labels {:audio-out "Saw" :pulse "Pulse" :tri "Tri" :sine "Sine" :pwm-saw "PWM Saw"}
         :members [{:name :frequency :kind :attribute :widget :param
                    :default 220 :min 0 :max 20000 :label "Freq" :scale :log}
                   {:name :detune :kind :attribute :widget :param
                    :default 0 :min -4800 :max 4800 :step 1 :label "Detune"
                    :doc "Pitch offset in cents. Connect a signal for exponential FM."}
                   {:name :pw :kind :attribute :widget :param
                    :default 0.5 :min 0 :max 1 :step 0.001 :label "PW"
                    :doc "Share of the cycle the pulse is high. The pulse swings ±1, so its mean moves with the width (2·PW − 1)."}
                   {:name :index :kind :attribute :widget :param
                    :default 0 :min 0 :max 10 :step 0.001 :label "FM Index" :scale :log
                    :doc "Depth of the FM input: the frequency becomes Freq · (1 + Index · FM). Past −1 it goes through zero and the phase runs backwards."}]}

   :ladder {:name "Ladder"
            :category :effect
            :capability "Four-pole ladder lowpass with saturating feedback: diode after the TB-303, transistor after Moog, or OTA after the IR3109 and CEM3320, with 6, 12 and 18 dB taps."
            :worklet-name "ladder-processor"
            :worklet-options {:numberOfOutputs 4
                              :outputChannelCount [1 1 1 1]
                              :channelCount 1
                              :channelCountMode "explicit"}
            :processor-options [:mode]
            :inputs [:audio-in]
            :outputs [:audio-out :lp1 :lp2 :lp3]
            :output-indices {:audio-out 0 :lp1 1 :lp2 2 :lp3 3}
            :output-labels {:audio-out "24dB" :lp1 "6dB" :lp2 "12dB" :lp3 "18dB"}
            :members [{:name :mode :kind :attribute :widget :enum
                       :enum ["diode" "transistor" "ota"] :default "diode" :label "Mode"}
                      {:name :frequency :kind :attribute :widget :param
                       :default 1000 :min 10 :max 20000 :label "Cutoff" :scale :log}
                      {:name :detune :kind :attribute :widget :param
                       :default 0 :min -9600 :max 9600 :step 1 :label "Detune"}
                      {:name :resonance :kind :attribute :widget :param
                       :default 0 :min 0 :max 1 :step 0.001 :label "Resonance"}
                      {:name :drive :kind :attribute :widget :param
                       :default 1 :min 0.5 :max 20 :step 0.01 :label "Drive" :scale :log}]}

   :svf {:name "SVF"
         :category :effect
         :capability "Two-pole state variable filter with saturating integrators: lowpass, highpass, bandpass and notch outputs simultaneously."
         :worklet-name "svf-processor"
         :worklet-options {:numberOfOutputs 4
                           :outputChannelCount [1 1 1 1]
                           :channelCount 1
                           :channelCountMode "explicit"}
         :inputs [:audio-in]
         :outputs [:audio-out :hp :bp :notch]
         :output-indices {:audio-out 0 :hp 1 :bp 2 :notch 3}
         :output-labels {:audio-out "LP" :hp "HP" :bp "BP" :notch "Notch"}
         :members [{:name :frequency :kind :attribute :widget :param
                    :default 1000 :min 10 :max 20000 :label "Cutoff" :scale :log}
                   {:name :detune :kind :attribute :widget :param
                    :default 0 :min -9600 :max 9600 :step 1 :label "Detune"}
                   {:name :resonance :kind :attribute :widget :param
                    :default 0 :min 0 :max 1 :step 0.001 :label "Resonance"}
                   {:name :drive :kind :attribute :widget :param
                    :default 1 :min 0.5 :max 20 :step 0.01 :label "Drive" :scale :log}]}

   :svf-hplp {:name "SVF HP+LP"
              :category :effect
              :capability "Two state variable filters in series, highpass then lowpass, in one oversampled processor after the Yamaha CS-80 dual VCF: independent cutoff, detune and resonance per stage, one shared drive."
              :worklet-name "svf-hplp-processor"
              :worklet-options {:numberOfOutputs 1
                                :outputChannelCount [1]
                                :channelCount 1
                                :channelCountMode "explicit"}
              :cells 2
              :inputs [:audio-in]
              :outputs [:audio-out]
              :members [{:name :hpFrequency :kind :attribute :widget :param
                         :default 100 :min 10 :max 20000 :label "HP cutoff" :scale :log}
                        {:name :hpDetune :kind :attribute :widget :param
                         :default 0 :min -9600 :max 9600 :step 1 :label "HP detune"}
                        {:name :hpResonance :kind :attribute :widget :param
                         :default 0 :min 0 :max 1 :step 0.001 :label "HP Res"}
                        {:name :lpFrequency :kind :attribute :widget :param
                         :default 1000 :min 10 :max 20000 :label "LP cutoff" :scale :log}
                        {:name :lpDetune :kind :attribute :widget :param
                         :default 0 :min -9600 :max 9600 :step 1 :label "LP detune"}
                        {:name :lpResonance :kind :attribute :widget :param
                         :default 0 :min 0 :max 1 :step 0.001 :label "LP Res"}
                        {:name :drive :kind :attribute :widget :param
                         :default 1 :min 0.5 :max 20 :step 0.01 :label "Drive" :scale :log}]}

   :korg35 {:name "Korg35"
            :category :effect
            :capability "Two-pole Sallen-Key filter with diode feedback clipping, after the MS-20: lowpass or highpass without passband loss."
            :worklet-name "korg35-processor"
            :worklet-options {:numberOfOutputs 1
                              :outputChannelCount [1]
                              :channelCount 1
                              :channelCountMode "explicit"}
            :processor-options [:mode]
            :inputs [:audio-in]
            :outputs [:audio-out]
            :members [{:name :mode :kind :attribute :widget :enum
                       :enum ["lowpass" "highpass"] :default "lowpass" :label "Mode"}
                      {:name :frequency :kind :attribute :widget :param
                       :default 1000 :min 10 :max 20000 :label "Cutoff" :scale :log}
                      {:name :detune :kind :attribute :widget :param
                       :default 0 :min -9600 :max 9600 :step 1 :label "Detune"}
                      {:name :resonance :kind :attribute :widget :param
                       :default 0 :min 0 :max 1 :step 0.001 :label "Resonance"}
                      {:name :drive :kind :attribute :widget :param
                       :default 1 :min 0.5 :max 20 :step 0.01 :label "Drive" :scale :log}]}

   :lfo {:name "LFO"
         :category :source
         :capability "Low-frequency oscillator with sine, triangle, saw, reverse saw, square, sample-and-hold and smooth random shapes, phase reset and a gated fade-in."
         :worklet-name "lfo-processor"
         :worklet-options {:numberOfInputs 2
                           :outputChannelCount [1]
                           :channelCount 1
                           :channelCountMode "explicit"}
         :processor-options [:shape]
         :inputs [:gate :trig]
         :input-indices {:gate 0 :trig 1}
         :input-labels {:gate "Gate" :trig "Trig"}
         :outputs [:audio-out]
         :members [{:name :rate :kind :attribute :widget :param
                    :default 2 :min 0.01 :max 50 :label "Rate" :scale :log
                    :doc "Cycles per second."}
                   {:name :delay :kind :attribute :widget :param
                    :default 0 :min 0 :max 10 :label "Delay" :scale :log
                    :doc "Seconds to fade in from each rising edge of the gate. Without a gate, or at zero, the level is full."}
                   {:name :phase :kind :attribute :widget :param
                    :default 0 :min 0 :max 1 :step 0.001 :label "Phase" :scale :linear
                    :doc "Phase offset in cycles, and the point a trigger restarts from."}
                   {:name :shape :kind :attribute :widget :enum
                    :enum ["sine" "triangle" "saw" "rev-saw" "square" "s&h" "random"]
                    :default "triangle" :label "Shape"}]}

   :fm-op {:name "FM Operator"
           :category :source
           :capability "Sine operator with through-zero phase modulation, frequency ratio and self-feedback."
           :worklet-name "fm-op-processor"
           :worklet-options {:numberOfInputs 1
                             :outputChannelCount [1]
                             :channelCount 1
                             :channelCountMode "explicit"}
           :inputs [:pm]
           :input-indices {:pm 0}
           :input-labels {:pm "PM"}
           :outputs [:audio-out]
           :members [{:name :frequency :kind :attribute :widget :param
                      :default 220 :min 0 :max 20000 :label "Freq" :scale :log}
                     {:name :detune :kind :attribute :widget :param
                      :default 0 :min -4800 :max 4800 :step 1 :label "Detune" :scale :linear}
                     {:name :ratio :kind :attribute :widget :param
                      :default 1 :min 0.25 :max 16 :step 0.01 :label "Ratio" :scale :log
                      :doc "Multiplies Freq, so a pitch signal can drive Freq directly."}
                     {:name :index :kind :attribute :widget :param
                      :default 1 :min 0 :max 16 :step 0.001 :label "Index" :scale :linear
                      :doc "Phase deviation in radians for a PM input of 1."}
                     {:name :feedback :kind :attribute :widget :param
                      :default 0 :min 0 :max 1 :step 0.001 :label "Feedback" :scale :linear
                      :doc "Self-modulation; 1 is pi/2 radians, a saw-like spectrum."}]}

   :supersaw {:name "Supersaw"
              :category :source
              :capability "Seven detuned band-limited sawtooths in stereo, after the Roland JP-8000."
              :worklet-name "supersaw-processor"
              :worklet-options {:numberOfInputs 0 :outputChannelCount [2]}
              :inputs []
              :outputs [:audio-out]
              :members [{:name :frequency :kind :attribute :widget :param
                         :default 220 :min 0 :max 20000 :label "Freq" :scale :log}
                        {:name :detune :kind :attribute :widget :param
                         :default 0 :min -4800 :max 4800 :step 1 :label "Detune" :scale :linear}
                        {:name :spread :kind :attribute :widget :param
                         :default 0.35 :min 0 :max 1 :step 0.001 :label "Spread" :scale :linear
                         :doc "Detune of the side voices, up to 110 cents for the outer pair."}
                        {:name :mix :kind :attribute :widget :param
                         :default 0.7 :min 0 :max 1 :step 0.001 :label "Mix" :scale :linear
                         :doc "Level of each side voice against the centre."}
                        {:name :width :kind :attribute :widget :param
                         :default 0.8 :min 0 :max 1 :step 0.001 :label "Width" :scale :linear
                         :doc "Stereo spread of the side voices."}]}

   :comb {:name "Comb"
          :category :effect
          :capability "Tuned feedback comb with damping, for plucked strings, resonators and flanging. Loop gain is not compensated."
          :worklet-name "comb-processor"
          :worklet-options {:numberOfInputs 1
                            :outputChannelCount [1]
                            :channelCount 1
                            :channelCountMode "explicit"}
          :inputs [:audio-in]
          :outputs [:audio-out]
          :members [{:name :frequency :kind :attribute :widget :param
                     :default 220 :min 20 :max 10000 :label "Freq" :scale :log}
                    {:name :detune :kind :attribute :widget :param
                     :default 0 :min -4800 :max 4800 :step 1 :label "Detune" :scale :linear}
                    {:name :feedback :kind :attribute :widget :param
                     :default 0.9 :min -0.995 :max 0.995 :step 0.001 :label "Feedback" :scale :linear
                     :doc "Loop gain. Negative values sound an octave lower with odd harmonics."}
                    {:name :damping :kind :attribute :widget :param
                     :default 0.2 :min 0 :max 1 :step 0.001 :label "Damping" :scale :linear
                     :doc "High-frequency loss per round trip."}
                    {:name :mix :kind :attribute :widget :param
                     :default 1 :min 0 :max 1 :step 0.001 :label "Mix" :scale :linear}]}

   :wavefold {:name "Wavefolder"
              :category :effect
              :capability "Sine or triangle wavefolder, or a sample-rate and bit-depth crusher."
              :worklet-name "wavefold-processor"
              :worklet-options {:numberOfInputs 1
                                :outputChannelCount [1]
                                :channelCount 1
                                :channelCountMode "explicit"}
              :processor-options [:mode]
              :inputs [:audio-in]
              :outputs [:audio-out]
              :members [{:name :drive :kind :attribute :widget :param
                         :default 2 :min 1 :max 16 :step 0.01 :label "Drive" :scale :log}
                        {:name :bias :kind :attribute :widget :param
                         :default 0 :min -1 :max 1 :step 0.001 :label "Bias" :scale :linear
                         :doc "Offset before folding, for even harmonics."}
                        {:name :mix :kind :attribute :widget :param
                         :default 1 :min 0 :max 1 :step 0.001 :label "Mix" :scale :linear}
                        {:name :mode :kind :attribute :widget :enum
                         :enum ["sine" "triangle" "crush"] :default "sine" :label "Mode"}]}

   :granular {:name "Granular"
              :category :source
              :capability "Granular playback of a loaded sample: density, scan position, grain length and spray."
              :worklet-name "granular-processor"
              :worklet-options {:numberOfInputs 0 :outputChannelCount [2]}
              :inputs []
              :outputs [:audio-out]
              :members [{:name :density :kind :attribute :widget :param :default 20 :min 0 :max 200 :label "Density" :scale :log}
                        {:name :scan :kind :attribute :widget :param :default 0 :min 0 :max 1 :label "Scan"}
                        {:name :grainMs :kind :attribute :widget :param :default 80 :min 5 :max 500 :scale :log :label "Grain ms"}
                        {:name :scanSpray :kind :attribute :widget :param :default 0 :min 0 :max 0.5 :label "Spray"}
                        {:name :panSpray :kind :attribute :widget :param :default 0 :min 0 :max 1 :label "Pan Spray"}
                        {:name :sample :kind :attribute :widget :object :label "Sample"}]}

   :noise {:name "Noise"
           :category :source
           :capability "White, pink or brown noise."
           :worklet-name "noise-processor"
           :processor-options [:type]
           :inputs []
           :outputs [:audio-out]
           :members [{:name :type :kind :attribute :widget :enum
                      :enum ["white" "pink" "brown"] :default "white" :label "Color"}]}

   :midi (assoc (midi-spec->custom (:midi midi/midi-node-specs)
                                   "Converts MIDI notes into pitch, gate, velocity, pitch-bend, aftertouch, 1 V/oct, trigger and mod wheel signals.")
                :cells 2)

   :midi-cc (midi-spec->custom (:midi-cc midi/midi-node-specs)
                               "Converts one MIDI Control Change controller into a signal between Min and Max.")

   :clock {:name "Clock"
           :category :midi
           :capability "Internal or external MIDI clock: outputs trigger/gate pulses and rate CV (Hz) for tempo-syncing LFOs, envelopes and samplers."
           :inputs []
           :outputs []
           :cv-outputs [:hz :trig]
           :event-outputs {:trig :gate}
           :output-labels {:hz "Hz" :trig "Trig"}
           :members [{:name :source :kind :attribute :widget :enum
                      :enum ["internal" "external"] :default "internal" :label "Source"}
                     {:name :bpm :kind :attribute :widget :number
                      :default 120 :min 20 :max 300 :step 0.1 :label "BPM"}
                     {:name :division :kind :attribute :widget :enum
                      :enum ["1/1" "1/2" "1/2T" "1/4" "1/4T" "1/8" "1/8T" "1/16" "1/16T"]
                      :default "1/4" :label "Div"}
                     {:name :trigLen :kind :attribute :widget :number
                      :default 50 :min 5 :max 1000 :step 5 :label "Trig ms"}
                     {:name :running :kind :attribute :widget :bool
                      :default true :label "Run"}]}})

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

(defn- member->param [{:keys [name widget label default min max enum presets scale step as construct?]}]
  (let [param-type (cond
                     (= :param widget)       :audio-param
                     (or enum (seq presets)) :enum
                     (= :bool widget)        :bool
                     (= :number widget)      :number)]
    (when (and label param-type (not construct?))
      [(or as name)
       (cond-> {:label label :type param-type}
         (some? default)   (assoc :default default)
         (some? min)       (assoc :min min)
         (some? max)       (assoc :max max)
         (or enum presets) (assoc :options (or enum presets))
         scale             (assoc :scale scale)
         step              (assoc :step step))])))

(defn- derive-params [members]
  (into {} (keep member->param) members))

(def ^:private passthrough-keys
  [:visual :face :cells :create-args :worklet-name :worklet-options
   :processor-options :input-indices :output-indices :cv-outputs :input-labels :output-labels :handle-inference
   :event-inputs :event-outputs])

(defn derive-node
  "Derives one catalog node by merging an override onto its Web Audio spec
   interface (when `:interface` is set) or normalizing a custom node."
  [model node-key spec]
  (let [extra (select-keys spec passthrough-keys)]
    (if-let [iface (:interface spec)]
      (let [raw (get-in model [:nodes iface])]
        (when-not raw
          (throw (ex-info (str "Unknown Web Audio interface: " iface)
                          {:node node-key :interface iface})))
        (let [overrides (:members spec)
              members (into (->> (:members raw)
                                 (filter shipped?)
                                 (mapv (fn [m] (merge-member m (get overrides (:name m))))))
                            (:extra-members spec))
              io (:io raw)]
          (cond-> (merge {:key        node-key
                          :name       (:name spec)
                          :label      (:name spec)
                          :category   (:category spec)
                          :interface  iface
                          :capability (:capability spec)
                          :io         io
                          :support    (:support raw)
                          :inputs     (if (contains? spec :inputs) (:inputs spec) (default-ports (:noi io) :audio-in))
                          :outputs    (if (contains? spec :outputs) (:outputs spec) (default-ports (:noo io) :audio-out))
                          :members    members
                          :params     (derive-params members)}
                         extra)
            (contains? spec :native-type) (assoc :native-type (:native-type spec)))))
      (let [members (vec (:members spec))]
        (merge {:key        node-key
                :name       (:name spec)
                :label      (:name spec)
                :category   (:category spec)
                :interface  nil
                :capability (:capability spec)
                :inputs     (vec (:inputs spec))
                :outputs    (vec (:outputs spec))
                :members    members
                :params     (derive-params members)}
               extra)))))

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

(def ^:private settable-widgets #{:param :enum :bool :number :object})

(defn- settable-members [node]
  (filterv #(and (contains? settable-widgets (:widget %))
                 (not (:hidden? %)))
           (:members node)))

(defn- order-non-params [members face-order]
  (if-not (seq face-order)
    members
    (let [by-name (into {} (map (juxt :name identity)) members)
          picked  (into [] (keep by-name) face-order)
          seen    (set (map :name picked))]
      (into picked (remove #(contains? seen (:name %))) members))))

(defn node-height
  "Height of the node shell in px: one square cell, or as many as `:cells`."
  [node]
  (* cell-size (:cells node 1)))

(defn face-rows
  "How many rows fit on the node face, its display included."
  [node]
  (quot (- (node-height node) header-height footer-height) row-height))

(defn- split-face [node]
  (let [settable   (settable-members node)
        params     (filterv #(= :param (:widget %)) settable)
        others     (order-non-params (filterv #(not= :param (:widget %)) settable) (:face node))
        ordered    (into params others)
        visual-r   (get-in node [:visual :rows] 0)
        limit      (max (count params) (- (face-rows node) visual-r))]
    {:rows   (vec (take limit ordered))
     :inside (vec (drop limit ordered))}))

(defn face
  "Ordered vector of members displayed on the node face: every
   `:param` first (they own left-edge handles), then remaining settable members
   in IDL order (or the override's `:face` order) while rows remain."
  [node]
  (:rows (split-face node)))

(defn inside
  "Settable members that did not fit on the node face."
  [node]
  (:inside (split-face node)))

(defn- member-default [node member-kw]
  (some #(when (= member-kw (:name %)) (:default %)) (:members node)))

(defn- resolve-rail-ports [node data io-key option-kw fallback-ports prefix]
  (let [io-val (get-in node [:io io-key])]
    (if (= :see-notes io-val)
      (let [n (long (or (get data option-kw) (member-default node option-kw) (count fallback-ports)))]
        (if (and (= n (count fallback-ports)) (seq fallback-ports))
          (vec fallback-ports)
          (mapv #(keyword (str prefix "-" %)) (range n))))
      (vec fallback-ports))))

(defn event-rows
  "Ordered event-input rows for `node` given `data`: declared `:event-inputs`
   followed by active parameter ADSR gates in face order."
  ([node] (event-rows node nil))
  ([node data]
   (let [static-rows (mapv (fn [[k kind]]
                             {:id k
                              :kind kind
                              :label (str/capitalize (name k))})
                           (:event-inputs node))
         automations (:automations data)
         gate-rows   (when (seq automations)
                       (into []
                             (keep (fn [m]
                                     (when (= :param (:widget m))
                                       (let [pk (or (:as m) (:name m))]
                                         (when-let [env (get automations pk)]
                                           {:id    (events/gate-handle pk)
                                            :kind  :gate
                                            :param pk
                                            :env   env
                                            :label (str (or (:label m) (name pk)) " Gate")})))))
                             (face node)))]
     (into static-rows gate-rows))))

(defn- controllers? [node]
  (= :midi-cc (:key node)))

(defn cv-output?
  "Whether `handle` of `node` carries a control signal. Handles of controllers
   added to a MIDI CC node count, whether or not the node has them now."
  [node handle]
  (let [handle (keyword handle)]
    (boolean (or (some #{handle} (:cv-outputs node))
                 (and handle (controllers? node) (controllers/handle? handle))))))

(defn- cv-outputs [node data]
  (into (vec (:cv-outputs node))
        (when (controllers? node) (map :handle (controllers/further data)))))

(defn- resolve-output-label [node id data]
  (let [label (get-in node [:output-labels id])
        cc    (when (controllers? node) (:cc (controllers/find-by-handle data id)))]
    (cond
      cc              (midi/cc-label (int (if (number? cc) cc 1)))
      (string? label) label
      :else           (str/capitalize (name id)))))

(defn output-rows
  ([node] (output-rows node nil))
  ([node data]
   (let [ev-outs (:event-outputs node)
         cv-outs (cv-outputs node data)
         cv-set  (set cv-outs)
         cv-rows (mapv (fn [id]
                         (cond-> {:id    id
                                  :label (resolve-output-label node id data)}
                           (get ev-outs id) (assoc :event-kind (get ev-outs id))))
                       cv-outs)
         ev-only (into []
                       (keep (fn [[id kind]]
                               (when-not (cv-set id)
                                 {:id          id
                                  :label       (resolve-output-label node id data)
                                  :event-kind  kind
                                  :event-only? true})))
                       ev-outs)]
     (into cv-rows ev-only))))

(defn handles
  ([node] (handles node nil))
  ([node data]
   (let [cv-outs    (vec (or (:cv-outputs node) []))
         top        (resolve-rail-ports node data :noi :numberOfInputs (:inputs node) "in")
         bottom     (if (seq cv-outs)
                      []
                      (resolve-rail-ports node data :noo :numberOfOutputs (:outputs node) "out"))
         face-rows  (face node)
         left       (vec (keep-indexed (fn [row m]
                                         (when (= :param (:widget m))
                                           [row m]))
                                       face-rows))
         ev-rows    (event-rows node data)
         ev-offset  (count face-rows)
         event-left (vec (map-indexed (fn [i ev] [(+ ev-offset i) ev]) ev-rows))
         out-offset (+ ev-offset (count ev-rows))
         right      (vec (map-indexed (fn [i out] [(+ out-offset i) out])
                                      (output-rows node data)))]
     {:top        top
      :bottom     bottom
      :left       left
      :event-left event-left
      :right      right})))

(defn- horizontal-rail [side handle-type y ports bank-id]
  (let [n (count ports)]
    (cond
      (zero? n) []
      (> n bank-threshold)
      [{:side side
        :id bank-id
        :type handle-type
        :signal :audio
        :x (/ (double cell-size) 2.0)
        :y (double y)
        :hit-size default-hit-size
        :bank? true
        :count n
        :ports ports}]
      :else
      (let [pitch (/ (double cell-size) (inc n))
            hit   (min default-hit-size pitch)]
        (vec (map-indexed
              (fn [i id]
                {:side side
                 :id id
                 :type handle-type
                 :signal :audio
                 :x (* pitch (inc i))
                 :y (double y)
                 :hit-size hit})
              ports))))))

(defn- row-center-y [row]
  (+ (double header-height) (* row (double row-height)) (/ (double row-height) 2.0)))

(defn geometry
  "Pure handle coordinates `[{:side :id :type :x :y :hit-size ...}]` for `node`
   (straddling the shell edge)."
  ([node] (geometry node nil))
  ([node data]
   (let [{:keys [top bottom left event-left right]} (handles node data)
         top-hs    (horizontal-rail :top :target 0 top :in-bank)
         bottom-hs (horizontal-rail :bottom :source (node-height node) bottom :out-bank)
         left-hs   (mapv (fn [[row m]]
                           {:side :left
                            :id (or (:as m) (:name m))
                            :type :target
                            :signal :cv
                            :x 0.0
                            :y (row-center-y row)
                            :row row
                            :hit-size default-hit-size})
                         left)
         ev-hs     (mapv (fn [[row ev]]
                           {:side :left
                            :id (:id ev)
                            :type :target
                            :signal :event
                            :event-kind (:kind ev)
                            :x 0.0
                            :y (row-center-y row)
                            :row row
                            :hit-size default-hit-size})
                         event-left)
         right-hs  (mapv (fn [[row {:keys [id event-kind event-only?]}]]
                           (cond-> {:side :right
                                    :id id
                                    :type :source
                                    :signal (if event-only? :event :cv)
                                    :x (double cell-size)
                                    :y (row-center-y row)
                                    :row row
                                    :hit-size default-hit-size}
                             event-kind (assoc :event-kind event-kind)))
                         right)]
     (-> []
         (into top-hs)
         (into bottom-hs)
         (into left-hs)
         (into ev-hs)
         (into right-hs)))))

(defn- interface->native-type [iface]
  (when (and iface (str/ends-with? iface "Node"))
    (subs iface 0 (- (count iface) 4))))

(defn legacy-node-specs
  "Projects `catalog` into the legacy `blzr.engine.specs/node-specs` map shape
   for existing runtime and app consumers."
  [catalog]
  (into {}
        (for [[k n] catalog
              :when (not= k :out)]
          (let [native-type (if (contains? n :native-type)
                              (:native-type n)
                              (interface->native-type (:interface n)))
                base (cond-> {:name (:name n)
                              :inputs (:inputs n)
                              :outputs (:outputs n)
                              :params (:params n)}
                       (not= :midi (:category n)) (assoc :native-type native-type)
                       (= :midi (:category n))    (assoc :category :midi-cv)
                       (:create-args n)           (assoc :create-args (:create-args n))
                       (:worklet-name n)          (assoc :worklet-name (:worklet-name n))
                       (:worklet-options n)       (assoc :worklet-options (:worklet-options n))
                       (:processor-options n)     (assoc :processor-options (:processor-options n))
                       (:input-indices n)         (assoc :input-indices (:input-indices n))
                       (:output-indices n)        (assoc :output-indices (:output-indices n))
                       (:cv-outputs n)            (assoc :cv-outputs (:cv-outputs n))
                       (:handle-inference n)      (assoc :handle-inference (:handle-inference n))
                       (:event-inputs n)          (assoc :event-inputs (:event-inputs n))
                       (:event-outputs n)         (assoc :event-outputs (:event-outputs n)))]
            [k base]))))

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

(def node-specs
  (legacy-node-specs nodes))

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
