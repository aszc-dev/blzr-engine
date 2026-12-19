// White, pink and brown noise. Pink is Paul Kellet's refined filter (a bank
// of one-pole lowpasses plus a direct path), designed at 44.1 kHz; its
// low-frequency poles are moved to the same frequencies at other rates. Brown
// is a unit-DC-gain one-pole at a fixed corner. Pink and brown are scaled to
// a common RMS computed from their filters, not measured.

const KELLET_RATE = 44100;
const PINK_POLES = [0.99886, 0.99332, 0.969, 0.8665, 0.55];
const PINK_GAINS = [0.0555179, 0.0750759, 0.153852, 0.3104856, 0.5329522];
// The Nyquist-side terms shape the top octave and stay as designed.
const PINK_NYQUIST_POLE = -0.7616;
const PINK_NYQUIST_GAIN = -0.016898;
const PINK_DIRECT = [0.5362, 0.115926];
const BROWN_CORNER_HZ = 150;
const COLOURED_RMS = 0.2;
const WHITE_VARIANCE = 1 / 3;

// Output power per unit input power of sum(g / (1 - p z^-1)) + sum(d_n z^-n).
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

function filterBank(poles, gains, direct, rms) {
    const scale = rms === undefined ? 1 : rms / Math.sqrt(WHITE_VARIANCE * powerGain(poles, gains, direct));
    return {
        poles: Float64Array.from(poles),
        gains: Float64Array.from(gains.map((g) => g * scale)),
        direct: Float64Array.from(direct.map((d) => d * scale)),
        state: new Float64Array(poles.length),
        history: new Float64Array(Math.max(1, direct.length))
    };
}

function pinkBank(rate) {
    const poles = PINK_POLES.map((p) => Math.pow(p, KELLET_RATE / rate));
    // Keeping g / (1 - p) keeps each shelf at the height Kellet designed.
    const gains = PINK_GAINS.map((g, i) => g * (1 - poles[i]) / (1 - PINK_POLES[i]));
    return filterBank([...poles, PINK_NYQUIST_POLE], [...gains, PINK_NYQUIST_GAIN], PINK_DIRECT, COLOURED_RMS);
}

function brownBank(rate) {
    const pole = Math.exp(-2 * Math.PI * BROWN_CORNER_HZ / rate);
    return filterBank([pole], [1 - pole], [], COLOURED_RMS);
}

class NoiseProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [];
    }

    constructor(options) {
        super();
        this.stopped = false;
        this.banks = {
            white: filterBank([], [], [1]),
            pink: pinkBank(sampleRate),
            brown: brownBank(sampleRate)
        };
        this.bank = this.banks.white;
        this.setType((options.processorOptions && options.processorOptions.type) || "white");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data.type !== undefined) this.setType(e.data.type);
        };
    }

    setType(type) {
        if (type in this.banks) this.bank = this.banks[type];
    }

    process(inputs, outputs) {
        if (this.stopped) return false;
        const { poles, gains, direct, state, history } = this.bank;
        const output = outputs[0];
        for (let ch = 0; ch < output.length; ch++) {
            const out = output[ch];
            for (let i = 0; i < out.length; i++) {
                for (let n = history.length - 1; n > 0; n--) history[n] = history[n - 1];
                history[0] = Math.random() * 2 - 1;
                let y = 0;
                for (let k = 0; k < poles.length; k++) {
                    state[k] = poles[k] * state[k] + gains[k] * history[0];
                    y += state[k];
                }
                for (let n = 0; n < direct.length; n++) y += direct[n] * history[n];
                out[i] = y;
            }
        }
        return true;
    }
}

registerProcessor("noise-processor", NoiseProcessor);
