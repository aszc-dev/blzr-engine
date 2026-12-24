/**
 * Tuned feedback comb, a Karplus-Strong waveguide without the 128-frame limit
 * of a graph feedback loop:
 *
 *   y[n] = x[n] + feedback * lowpass(y[n - D])
 *
 * D is sr / f less the phase delay of the damping lowpass at the resonance,
 * read with linear interpolation, and at least one sample. With negative
 * feedback only odd harmonics of f / 2 resonate, so the pitch is an octave
 * below f. f is frequency * 2^(detune / 1200), held within 20 Hz and sr / 2.
 *
 * The lowpass is a one-pole with unit DC gain and pole (0.9 damping)^(48000/sr),
 * so its corner does not move with the sample rate. Loop gain is not
 * compensated: the peak can reach input / (1 - |feedback|).
 *
 * Input 0: signal; unconnected reads as 0 and the loop rings out. Output 0.
 * Parameters (a-rate): frequency, detune (cents), feedback, damping, mix.
 * Messages: { stop: true } ends the processor.
 */
const MIN_HZ = 20;
const MAX_FEEDBACK = 0.995;
const MAX_POLE = 0.9;
const POLE_RATE = 48000;
const FLUSH = 1e-30;

class CombProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 220, minValue: 20, maxValue: 10000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -4800, maxValue: 4800, automationRate: "a-rate" },
            { name: "feedback", defaultValue: 0.9, minValue: -MAX_FEEDBACK, maxValue: MAX_FEEDBACK, automationRate: "a-rate" },
            { name: "damping", defaultValue: 0.2, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "mix", defaultValue: 1, minValue: 0, maxValue: 1, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        let size = 1;
        while (size < sampleRate / MIN_HZ + 2) size *= 2;
        this.buffer = new Float64Array(size);
        this.index = 0;
        this.low = 0;
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastDamping = NaN;
        this.lastInverted = false;
        this.pole = 0;
        this.delay = 1;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
    }

    tune(frequency, detune, damping, inverted) {
        this.lastFrequency = frequency;
        this.lastDetune = detune;
        this.lastDamping = damping;
        this.lastInverted = inverted;
        const f = Math.min(sampleRate / 2, Math.max(MIN_HZ, frequency * Math.pow(2, detune / 1200)));
        const pole = damping > 0 ? Math.pow(MAX_POLE * damping, POLE_RATE / sampleRate) : 0;
        const w = (inverted ? Math.PI : 2 * Math.PI) * f / sampleRate;
        const lag = Math.atan2(pole * Math.sin(w), 1 - pole * Math.cos(w)) / w;
        this.pole = pole;
        this.delay = Math.max(1, sampleRate / f - lag);
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const out = outputs[0]?.[0];
        if (!out) return true;
        const input = inputs[0]?.[0];
        const { frequency, detune, feedback, damping, mix } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const bStep = feedback.length > 1 ? 1 : 0;
        const kStep = damping.length > 1 ? 1 : 0;
        const mStep = mix.length > 1 ? 1 : 0;
        const buffer = this.buffer;
        const mask = buffer.length - 1;
        let index = this.index;
        let low = this.low;

        for (let i = 0; i < out.length; i++) {
            const f = frequency[i * fStep], d = detune[i * dStep], k = damping[i * kStep];
            const gain = feedback[i * bStep];
            if (f !== this.lastFrequency || d !== this.lastDetune || k !== this.lastDamping
                || (gain < 0) !== this.lastInverted) {
                this.tune(f, d, k, gain < 0);
            }
            const whole = Math.floor(this.delay);
            const fraction = this.delay - whole;
            const near = buffer[(index - whole) & mask];
            const far = buffer[(index - whole - 1) & mask];
            low = (1 - this.pole) * (near + fraction * (far - near)) + this.pole * low;
            if (Math.abs(low) < FLUSH) low = 0;
            const x = input ? input[i] : 0;
            let y = x + gain * low;
            if (Math.abs(y) < FLUSH) y = 0;
            buffer[index] = y;
            index = (index + 1) & mask;
            out[i] = x + mix[i * mStep] * (y - x);
        }

        this.index = index;
        this.low = low;
        return true;
    }
}

registerProcessor("comb-processor", CombProcessor);
