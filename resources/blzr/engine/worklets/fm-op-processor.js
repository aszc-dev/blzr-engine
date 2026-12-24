/**
 * Sine phase-modulation operator with through-zero PM and one-sample
 * self-feedback:
 *
 *   y = sin(2 pi phase + index * pm + feedback * pi/2 * (y1 + y2) / 2)
 *
 * The phase advances at frequency * ratio * 2^(detune / 1200), at most half
 * the sample rate. The two-sample average of the feedback keeps the loop from
 * oscillating at Nyquist only while its depth stays below 2 radians, which
 * sets the pi/2 full scale.
 *
 * Input 0: phase modulation; unconnected reads as 0. Output 0: sine.
 * Parameters (a-rate): frequency, detune (cents), ratio, index (radians),
 * feedback.
 * Messages: { stop: true } ends the processor.
 */
const TWO_PI = 2 * Math.PI;
const FEEDBACK_RADIANS = Math.PI / 2;

class FmOpProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 220, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -4800, maxValue: 4800, automationRate: "a-rate" },
            { name: "ratio", defaultValue: 1, minValue: 0.25, maxValue: 16, automationRate: "a-rate" },
            { name: "index", defaultValue: 1, minValue: 0, maxValue: 16, automationRate: "a-rate" },
            { name: "feedback", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.phase = 0;
        this.y1 = 0;
        this.y2 = 0;
        this.lastDetune = 0;
        this.detuneRatio = 1;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const out = outputs[0]?.[0];
        if (!out) return true;
        const pm = inputs[0]?.[0];
        const { frequency, detune, ratio, index, feedback } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const rStep = ratio.length > 1 ? 1 : 0;
        const iStep = index.length > 1 ? 1 : 0;
        const bStep = feedback.length > 1 ? 1 : 0;
        let phase = this.phase;
        let y1 = this.y1;
        let y2 = this.y2;

        for (let i = 0; i < out.length; i++) {
            const cents = detune[i * dStep];
            if (cents !== this.lastDetune) {
                this.lastDetune = cents;
                this.detuneRatio = Math.pow(2, cents / 1200);
            }
            const modulation = pm ? index[i * iStep] * pm[i] : 0;
            const self = 0.5 * (y1 + y2) * feedback[i * bStep] * FEEDBACK_RADIANS;
            const y = Math.sin(TWO_PI * phase + modulation + self) || 0;
            out[i] = y;
            y2 = y1;
            y1 = y;
            const dt = frequency[i * fStep] * this.detuneRatio * ratio[i * rStep] / sampleRate;
            phase += Math.min(dt, 0.5);
            if (phase >= 1) phase -= 1;
        }

        this.phase = phase;
        this.y1 = y1;
        this.y2 = y2;
        return true;
    }
}

registerProcessor("fm-op-processor", FmOpProcessor);
