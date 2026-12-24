/**
 * Low-frequency oscillator with a fade-in delay, phase reset and random
 * shapes. Not band-limited.
 *
 * Gate and trigger are Schmitt triggers that go high at 0.5 and low below
 * 0.25. With a gate connected and `delay` above zero, the output is silent
 * until the first rising edge; each rising edge restarts a linear fade from
 * zero over `delay` seconds, which carries on after the gate drops. A rising
 * trigger restarts the cycle at `phase` and draws a new random value.
 *
 * "s&h" holds one random value per cycle; "random" eases from each value to
 * the next along a half cosine.
 *
 * Input 0: gate. Input 1: trigger. Output 0: the wave in [-1, 1].
 * Parameters: rate (a-rate), phase (a-rate), delay (k-rate).
 * Options: processorOptions.shape, "triangle" (default), "sine", "saw",
 * "rev-saw", "square", "s&h" or "random", and processorOptions.seed, an
 * integer; without a seed each instance starts from Math.random.
 * Messages: { stop: true } ends the processor; { shape } switches the shape.
 */
const HIGH = 0.5;
const LOW = 0.25;
const SINE = 0, TRIANGLE = 1, SAW = 2, REV_SAW = 3, SQUARE = 4, STEPPED = 5, SMOOTH = 6;
const SHAPES = {
    "sine": SINE, "triangle": TRIANGLE, "saw": SAW, "rev-saw": REV_SAW,
    "square": SQUARE, "s&h": STEPPED, "random": SMOOTH
};
const TWO_PI = 2 * Math.PI;

class LfoProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "rate", defaultValue: 2, minValue: 0.01, maxValue: 50, automationRate: "a-rate" },
            { name: "delay", defaultValue: 0, minValue: 0, maxValue: 10, automationRate: "k-rate" },
            { name: "phase", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        const seed = options?.processorOptions?.seed;
        const entropy = seed !== undefined ? seed >>> 0 : (Math.random() * 4294967296) >>> 0;
        this.rng = Math.imul(entropy ^ 0x9E3779B9, 0x85EBCA6B) >>> 0 || 1;
        this.cycle = 0;
        this.fade = 0;
        this.started = false;
        this.gateHigh = false;
        this.trigHigh = false;
        this.from = this.random();
        this.to = this.random();
        this.value = 0;
        this.shape = TRIANGLE;
        this.setShape(options?.processorOptions?.shape);
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data) this.setShape(e.data.shape);
        };
    }

    setShape(shape) {
        if (shape in SHAPES) this.shape = SHAPES[shape];
    }

    random() {
        let x = this.rng;
        x ^= x << 13;
        x ^= x >>> 17;
        x ^= x << 5;
        this.rng = x >>> 0;
        return this.rng / 2147483648 - 1;
    }

    wave(p) {
        switch (this.shape) {
        case SINE: return Math.sin(TWO_PI * p);
        case TRIANGLE: return p < 0.25 ? 4 * p : p < 0.75 ? 2 - 4 * p : 4 * p - 4;
        case SAW: return 2 * p - 1;
        case REV_SAW: return 1 - 2 * p;
        case SQUARE: return p < 0.5 ? 1 : -1;
        case STEPPED: return this.from;
        default: return this.from + (this.to - this.from) * (0.5 - 0.5 * Math.cos(Math.PI * p));
        }
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const out = outputs[0]?.[0];
        if (!out) return true;
        const gate = inputs[0]?.[0];
        const trig = inputs[1]?.[0];
        const rate = parameters.rate;
        const phase = parameters.phase;
        const rateStep = rate.length > 1 ? 1 : 0;
        const phaseStep = phase.length > 1 ? 1 : 0;
        const delay = parameters.delay[0];
        const fading = gate !== undefined && delay > 0;
        const fadeStep = fading ? 1 / (delay * sampleRate) : 0;

        for (let i = 0; i < out.length; i++) {
            const g = gate ? gate[i] : 0;
            const t = trig ? trig[i] : 0;
            if (!this.gateHigh && g >= HIGH) {
                this.gateHigh = true;
                this.fade = 0;
                this.started = true;
            } else if (this.gateHigh && g < LOW) {
                this.gateHigh = false;
            }
            if (!this.trigHigh && t >= HIGH) {
                this.trigHigh = true;
                this.cycle = 0;
                this.from = this.shape === SMOOTH ? this.value : this.to;
                this.to = this.random();
            } else if (this.trigHigh && t < LOW) {
                this.trigHigh = false;
            }

            const position = this.cycle + phase[i * phaseStep];
            this.value = this.wave(position - Math.floor(position));
            if (fading) {
                out[i] = this.value * this.fade;
                if (this.started) this.fade = Math.min(1, this.fade + fadeStep);
            } else {
                out[i] = this.value;
            }

            const next = position + rate[i * rateStep] / sampleRate;
            if (Math.floor(next) > Math.floor(position)) {
                this.from = this.to;
                this.to = this.random();
            }
            this.cycle += next - position;
            if (this.cycle >= 1) this.cycle -= 1;
        }
        return true;
    }
}

registerProcessor("lfo-processor", LfoProcessor);
