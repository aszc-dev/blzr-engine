/**
 * White, pink and brown noise from a seedable mulberry32 generator.
 *
 * Pink is Paul Kellet's refined filter (a bank of one-pole lowpasses plus a
 * direct path), designed at 44.1 kHz; its low-frequency poles are moved to the
 * same frequencies at other rates and the Nyquist-side terms stay as designed.
 * Brown is a unit-DC-gain one-pole at a fixed 150 Hz corner. Pink and brown
 * are scaled to RMS 0.2 from their filters' power gain, not measured. Every
 * output channel has its own filter state and draws its own noise.
 *
 * No inputs. Output 0: noise.
 * Options: processorOptions.type, "white" (default), "pink" or "brown", and
 * processorOptions.seed, an integer; without a seed each instance starts from
 * Math.random.
 * Messages: { stop: true } ends the processor; { type } switches the colour.
 */
const KELLET_RATE = 44100;
const PINK_POLES = [0.99886, 0.99332, 0.969, 0.8665, 0.55];
const PINK_GAINS = [0.0555179, 0.0750759, 0.153852, 0.3104856, 0.5329522];
const PINK_NYQUIST_POLE = -0.7616;
const PINK_NYQUIST_GAIN = -0.016898;
const PINK_DIRECT = [0.5362, 0.115926];
const BROWN_CORNER_HZ = 150;
const COLOURED_RMS = 0.2;
const WHITE_VARIANCE = 1 / 3;
const WHITE = 0, PINK = 1, BROWN = 2;
const TYPES = { white: WHITE, pink: PINK, brown: BROWN };
const STATE_SIZE = 8;
const BROWN_SLOT = 7;
const FLUSH = 1e-30;

function powerGain(poles, gains, direct) {
    let s = 0;
    for (let i = 0; i < poles.length; i++) {
        for (let j = 0; j < poles.length; j++) s += gains[i] * gains[j] / (1 - poles[i] * poles[j]);
    }
    for (let n = 0; n < direct.length; n++) {
        let fromPoles = 0;
        for (let i = 0; i < poles.length; i++) fromPoles += gains[i] * Math.pow(poles[i], n);
        s += direct[n] * (2 * fromPoles + direct[n]);
    }
    return s;
}

function pinkCoefficients(rate) {
    const poles = PINK_POLES.map((p) => Math.pow(p, KELLET_RATE / rate));
    const gains = PINK_GAINS.map((g, i) => g * (1 - poles[i]) / (1 - PINK_POLES[i]));
    const allPoles = [...poles, PINK_NYQUIST_POLE];
    const allGains = [...gains, PINK_NYQUIST_GAIN];
    const scale = COLOURED_RMS / Math.sqrt(WHITE_VARIANCE * powerGain(allPoles, allGains, PINK_DIRECT));
    return {
        poles: Float64Array.from(allPoles),
        gains: Float64Array.from(allGains, (g) => g * scale),
        direct0: PINK_DIRECT[0] * scale,
        direct1: PINK_DIRECT[1] * scale
    };
}

function brownCoefficients(rate) {
    const pole = Math.exp(-2 * Math.PI * BROWN_CORNER_HZ / rate);
    const scale = COLOURED_RMS / Math.sqrt(WHITE_VARIANCE * powerGain([pole], [1 - pole], []));
    return { pole, gain: (1 - pole) * scale };
}

function renderWhite(out, s) {
    for (let i = 0; i < out.length; i++) {
        s = (s + 0x6D2B79F5) | 0;
        let t = Math.imul(s ^ (s >>> 15), 1 | s);
        t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
        out[i] = ((t ^ (t >>> 14)) >>> 0) / 2147483648 - 1;
    }
    return s;
}

function renderPink(out, s, state, c) {
    const poles = c.poles, gains = c.gains;
    const p0 = poles[0], p1 = poles[1], p2 = poles[2], p3 = poles[3], p4 = poles[4], p5 = poles[5];
    const g0 = gains[0], g1 = gains[1], g2 = gains[2], g3 = gains[3], g4 = gains[4], g5 = gains[5];
    const d0 = c.direct0, d1 = c.direct1;
    let b0 = state[0], b1 = state[1], b2 = state[2], b3 = state[3], b4 = state[4], b5 = state[5];
    let prev = state[6];
    for (let i = 0; i < out.length; i++) {
        s = (s + 0x6D2B79F5) | 0;
        let t = Math.imul(s ^ (s >>> 15), 1 | s);
        t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
        const x = ((t ^ (t >>> 14)) >>> 0) / 2147483648 - 1;
        b0 = p0 * b0 + g0 * x;
        b1 = p1 * b1 + g1 * x;
        b2 = p2 * b2 + g2 * x;
        b3 = p3 * b3 + g3 * x;
        b4 = p4 * b4 + g4 * x;
        b5 = p5 * b5 + g5 * x;
        out[i] = b0 + b1 + b2 + b3 + b4 + b5 + d0 * x + d1 * prev;
        prev = x;
    }
    state[0] = Math.abs(b0) < FLUSH ? 0 : b0;
    state[1] = Math.abs(b1) < FLUSH ? 0 : b1;
    state[2] = Math.abs(b2) < FLUSH ? 0 : b2;
    state[3] = Math.abs(b3) < FLUSH ? 0 : b3;
    state[4] = Math.abs(b4) < FLUSH ? 0 : b4;
    state[5] = Math.abs(b5) < FLUSH ? 0 : b5;
    state[6] = prev;
    return s;
}

function renderBrown(out, s, state, c) {
    const pole = c.pole, gain = c.gain;
    let y = state[BROWN_SLOT];
    for (let i = 0; i < out.length; i++) {
        s = (s + 0x6D2B79F5) | 0;
        let t = Math.imul(s ^ (s >>> 15), 1 | s);
        t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
        y = pole * y + gain * (((t ^ (t >>> 14)) >>> 0) / 2147483648 - 1);
        out[i] = y;
    }
    state[BROWN_SLOT] = Math.abs(y) < FLUSH ? 0 : y;
    return s;
}

class NoiseProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [];
    }

    constructor(options) {
        super();
        this.stopped = false;
        const seed = options?.processorOptions?.seed;
        this.rng = seed !== undefined ? seed >>> 0 : (Math.random() * 4294967296) >>> 0;
        this.pink = pinkCoefficients(sampleRate);
        this.brown = brownCoefficients(sampleRate);
        this.states = [new Float64Array(STATE_SIZE), new Float64Array(STATE_SIZE)];
        this.type = WHITE;
        this.setType(options?.processorOptions?.type || "white");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && e.data.type !== undefined) this.setType(e.data.type);
        };
    }

    setType(type) {
        if (type in TYPES) this.type = TYPES[type];
    }

    channelState(channel) {
        while (this.states.length <= channel) this.states.push(new Float64Array(STATE_SIZE));
        return this.states[channel];
    }

    process(inputs, outputs) {
        if (this.stopped) return false;
        const output = outputs[0];
        if (!output) return true;
        let s = this.rng;
        for (let ch = 0; ch < output.length; ch++) {
            if (this.type === PINK) s = renderPink(output[ch], s, this.channelState(ch), this.pink);
            else if (this.type === BROWN) s = renderBrown(output[ch], s, this.channelState(ch), this.brown);
            else s = renderWhite(output[ch], s);
        }
        this.rng = s;
        return true;
    }
}

registerProcessor("noise-processor", NoiseProcessor);
