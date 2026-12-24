/**
 * Seven polyBLEP sawtooths: one centre and three pairs detuned symmetrically
 * in cents, in stereo.
 *
 * `spread` follows the detune curve of the Roland JP-8000 as fitted by
 * A. Szabo, "How to Emulate the Super Saw" (2010), shifted and scaled to run
 * from 0 to 1; at 1 the outer pair sits 110 cents off the centre. The pairs
 * keep the JP-8000's relative offsets, averaged over each pair. `mix` is the
 * gain of each side voice against the centre, and the sum is divided by
 * sqrt(1 + 6 mix^2), the RMS of uncorrelated voices; the peak can reach
 * sqrt(7). `width` pans the two voices of a pair apart with equal power,
 * alternating which side takes the flat one.
 *
 * No inputs. Output 0: stereo.
 * Parameters (a-rate): frequency, detune (cents), spread, mix, width.
 * Options: processorOptions.seed, an integer that draws the initial phases;
 * without one every instance starts from the same fixed phases.
 * Messages: { stop: true } ends the processor.
 */
const VOICES = 7;
const PAIRS = 3;
const OUTER_CENTS = 110;
const PAIR_OFFSETS = [0.1813, 0.575, 1];
const FLAT_SIDES = [-1, 1, -1];
const INITIAL_PHASES = [0.137, 0.771, 0.412, 0.903, 0.268, 0.639, 0.054];
const CURVE = [
    10028.7312891634, -50818.8652045924, 111363.4808729368, -138150.6761080548,
    106649.6679158292, -53046.9642751875, 17019.9518580080, -3425.0836591318,
    404.2703938388, -24.1878824391, 0.6717417634, 0.0030115596
];

function fitted(x) {
    let y = 0;
    for (let i = 0; i < CURVE.length; i++) y = y * x + CURVE[i];
    return y;
}

const CURVE_FLOOR = fitted(0);
const CURVE_RANGE = fitted(1) - CURVE_FLOOR;

function seededPhases(seed) {
    let x = Math.imul((seed >>> 0) ^ 0x9E3779B9, 0x85EBCA6B) >>> 0 || 1;
    return Array.from({ length: VOICES }, () => {
        x ^= x << 13;
        x ^= x >>> 17;
        x ^= x << 5;
        return (x >>> 0) / 4294967296;
    });
}

function saw(p, dt) {
    let y = 2 * p - 1;
    if (p < dt) {
        const t = p / dt;
        y -= t + t - t * t - 1;
    } else if (p > 1 - dt) {
        const t = (p - 1) / dt;
        y -= t * t + t + t + 1;
    }
    return y;
}

class SupersawProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 220, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -4800, maxValue: 4800, automationRate: "a-rate" },
            { name: "spread", defaultValue: 0.35, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "mix", defaultValue: 0.7, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "width", defaultValue: 0.8, minValue: 0, maxValue: 1, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        const seed = options?.processorOptions?.seed;
        this.phases = Float64Array.from(seed === undefined ? INITIAL_PHASES : seededPhases(seed));
        this.ratios = new Float64Array(VOICES).fill(1);
        this.near = 1;
        this.far = 1;
        this.lastDetune = 0;
        this.detuneRatio = 1;
        this.lastSpread = -1;
        this.lastWidth = -1;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
    }

    setSpread(spread) {
        this.lastSpread = spread;
        const cents = OUTER_CENTS * Math.max(0, fitted(spread) - CURVE_FLOOR) / CURVE_RANGE;
        for (let k = 0; k < PAIRS; k++) {
            const up = Math.pow(2, cents * PAIR_OFFSETS[k] / 1200);
            this.ratios[1 + 2 * k] = 1 / up;
            this.ratios[2 + 2 * k] = up;
        }
    }

    setWidth(width) {
        this.lastWidth = width;
        const angle = (1 - width) * Math.PI / 4;
        this.near = Math.SQRT2 * Math.cos(angle);
        this.far = Math.SQRT2 * Math.sin(angle);
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const left = outputs[0]?.[0];
        if (!left) return true;
        const right = outputs[0][1];
        const { frequency, detune, spread, mix, width } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const sStep = spread.length > 1 ? 1 : 0;
        const mStep = mix.length > 1 ? 1 : 0;
        const wStep = width.length > 1 ? 1 : 0;
        const phases = this.phases;
        const ratios = this.ratios;

        for (let i = 0; i < left.length; i++) {
            const cents = detune[i * dStep];
            if (cents !== this.lastDetune) {
                this.lastDetune = cents;
                this.detuneRatio = Math.pow(2, cents / 1200);
            }
            if (spread[i * sStep] !== this.lastSpread) this.setSpread(spread[i * sStep]);
            if (width[i * wStep] !== this.lastWidth) this.setWidth(width[i * wStep]);
            const dt = frequency[i * fStep] * this.detuneRatio / sampleRate;
            const level = mix[i * mStep];
            let l = 0, r = 0;
            for (let v = 0; v < VOICES; v++) {
                const step = Math.min(dt * ratios[v], 0.5);
                const y = saw(phases[v], step);
                phases[v] += step;
                if (phases[v] >= 1) phases[v] -= 1;
                if (v === 0) {
                    l += y;
                    r += y;
                } else {
                    const flat = (v & 1) === 1;
                    const onLeft = flat === (FLAT_SIDES[(v - 1) >> 1] < 0);
                    l += level * y * (onLeft ? this.near : this.far);
                    r += level * y * (onLeft ? this.far : this.near);
                }
            }
            const gain = 1 / Math.sqrt(1 + (VOICES - 1) * level * level);
            left[i] = l * gain;
            if (right) right[i] = r * gain;
        }
        return true;
    }
}

registerProcessor("supersaw-processor", SupersawProcessor);
