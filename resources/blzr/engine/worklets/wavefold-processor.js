/**
 * Wavefolder and lo-fi crusher.
 *
 * "sine" is sin(drive (x + bias)) and "triangle" a triangle fold of the same
 * argument that is linear within ±1. Both run 4x oversampled through 65-tap
 * Blackman-windowed sincs at 0.45 of the base rate, which delay the wet and
 * the dry signal by 16 samples.
 *
 * "crush" holds the input at 48000 / drive^2 Hz, at most the sample rate, and
 * rounds x + bias to 16 - 3.5 log2(drive) bits, without delay.
 *
 * In every mode the response to bias alone is subtracted and the remainder
 * scaled to fit ±1, then a 5 Hz highpass removes the DC the signal leaves and
 * the result is clipped to ±1.
 *
 * Input 0: signal; unconnected reads as 0. Output 0.
 * Parameters (a-rate): drive, bias, mix.
 * Options: processorOptions.mode, "sine" (default), "triangle" or "crush".
 * Messages: { stop: true } ends the processor; { mode } switches the mode.
 */
const SINE = 0, TRIANGLE = 1, CRUSH = 2;
const MODES = { sine: SINE, triangle: TRIANGLE, crush: CRUSH };
const FACTOR = 4;
const TAPS = 65;
const PHASE_TAPS = Math.ceil(TAPS / FACTOR);
const LATENCY = (TAPS - 1) / FACTOR;
const RING = 128;
const MASK = RING - 1;
const DC_HZ = 5;
const CRUSH_RATE = 48000;
const FLUSH = 1e-20;

function lowpassTaps() {
    const taps = new Float64Array(TAPS);
    const cutoff = 0.45 / FACTOR;
    let sum = 0;
    for (let n = 0; n < TAPS; n++) {
        const t = n - (TAPS - 1) / 2;
        const sinc = t === 0 ? 2 * cutoff : Math.sin(2 * Math.PI * cutoff * t) / (Math.PI * t);
        const w = 2 * Math.PI * n / (TAPS - 1);
        taps[n] = sinc * (0.42 - 0.5 * Math.cos(w) + 0.08 * Math.cos(2 * w));
        sum += taps[n];
    }
    for (let n = 0; n < TAPS; n++) taps[n] /= sum;
    return taps;
}

function triangle(u) {
    const p = (u - 1) / 4;
    return Math.abs(4 * (p - Math.floor(p)) - 2) - 1;
}

class WavefoldProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "drive", defaultValue: 2, minValue: 1, maxValue: 16, automationRate: "a-rate" },
            { name: "bias", defaultValue: 0, minValue: -1, maxValue: 1, automationRate: "a-rate" },
            { name: "mix", defaultValue: 1, minValue: 0, maxValue: 1, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        this.taps = lowpassTaps();
        this.inputs = new Float64Array(RING);
        this.folded = new Float64Array(RING);
        this.at = 0;
        this.foldedAt = 0;
        this.clock = 1;
        this.held = 0;
        this.dcPole = Math.exp(-2 * Math.PI * DC_HZ / sampleRate);
        this.dcIn = 0;
        this.dcOut = 0;
        this.mode = SINE;
        this.setMode(options?.processorOptions?.mode);
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        if (mode in MODES) this.mode = MODES[mode];
    }

    fold(x, drive, bias) {
        let y, rest;
        if (this.mode === SINE) {
            rest = Math.sin(drive * bias);
            y = Math.sin(drive * (x + bias)) - rest;
        } else {
            rest = triangle(drive * bias);
            y = triangle(drive * (x + bias)) - rest;
        }
        return y / (1 + Math.abs(rest));
    }

    oversampled(drive, bias) {
        const taps = this.taps, inputs = this.inputs, folded = this.folded;
        for (let phase = 0; phase < FACTOR; phase++) {
            let x = 0;
            for (let k = 0, n = phase; k < PHASE_TAPS && n < TAPS; k++, n += FACTOR) {
                x += taps[n] * inputs[(this.at - k) & MASK];
            }
            this.foldedAt = (this.foldedAt + 1) & MASK;
            folded[this.foldedAt] = this.fold(FACTOR * x, drive, bias);
        }
        const newest = this.foldedAt - (FACTOR - 1);
        let y = 0;
        for (let n = 0; n < TAPS; n++) y += taps[n] * folded[(newest - n) & MASK];
        return y;
    }

    crushed(x, drive, bias) {
        this.clock += Math.min(1, CRUSH_RATE / (drive * drive * sampleRate));
        if (this.clock >= 1) {
            this.clock -= 1;
            this.held = x;
        }
        const step = Math.pow(2, 1 - (16 - 3.5 * Math.log2(drive)));
        const rest = step * Math.round(bias / step);
        return (step * Math.round((this.held + bias) / step) - rest) / (1 + Math.abs(rest));
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const out = outputs[0]?.[0];
        if (!out) return true;
        const input = inputs[0]?.[0];
        const { drive, bias, mix } = parameters;
        const dStep = drive.length > 1 ? 1 : 0;
        const bStep = bias.length > 1 ? 1 : 0;
        const mStep = mix.length > 1 ? 1 : 0;

        for (let i = 0; i < out.length; i++) {
            const x = input ? input[i] : 0;
            this.at = (this.at + 1) & MASK;
            this.inputs[this.at] = x;
            const d = drive[i * dStep], b = bias[i * bStep];
            const crush = this.mode === CRUSH;
            const wet = crush ? this.crushed(x, d, b) : this.oversampled(d, b);
            const dry = crush ? x : this.inputs[(this.at - LATENCY) & MASK];
            let y = wet - this.dcIn + this.dcPole * this.dcOut;
            if (Math.abs(y) < FLUSH) y = 0;
            this.dcIn = wet;
            this.dcOut = y;
            out[i] = dry + mix[i * mStep] * (Math.max(-1, Math.min(1, y)) - dry);
        }
        return true;
    }
}

registerProcessor("wavefold-processor", WavefoldProcessor);
