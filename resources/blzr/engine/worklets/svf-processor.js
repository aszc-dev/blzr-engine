const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const HEADROOM = 2;
const DAMP_HEADROOM = 0.5;
const DAMP_LIMIT = 0.5;
const TAPER_DB = 40;
const TAPER_END = 0.97;
const SELF_OSC_DAMP = -0.04;

function designAntialiasFir() {
    const h = new Float64Array(FIR_TAPS);
    const fc = 0.45 / OVERSAMPLE;
    const mid = (FIR_TAPS - 1) / 2;
    let sum = 0;
    for (let i = 0; i < FIR_TAPS; i++) {
        const t = i - mid;
        const sinc = 2 * fc * (t === 0 ? 1 : Math.sin(2 * Math.PI * fc * t) / (2 * Math.PI * fc * t));
        const w = 0.42 - 0.5 * Math.cos(2 * Math.PI * i / (FIR_TAPS - 1))
                       + 0.08 * Math.cos(4 * Math.PI * i / (FIR_TAPS - 1));
        h[i] = sinc * w;
        sum += h[i];
    }
    for (let i = 0; i < FIR_TAPS; i++) h[i] /= sum;
    return h;
}

const FIR = designAntialiasFir();

function decimate(history, start) {
    let sum = 0;
    for (let i = 0, j = start, k = start + FIR_TAPS - 1; i < FIR_TAPS / 2; i++, j++, k--) {
        sum += FIR[i] * (history[j] + history[k]);
    }
    return sum;
}

function dampingFromResonance(raw) {
    if (raw <= TAPER_END) return Math.SQRT2 * Math.pow(10, -TAPER_DB * raw / 20);
    const atEnd = Math.SQRT2 * Math.pow(10, -TAPER_DB * TAPER_END / 20);
    return atEnd + (SELF_OSC_DAMP - atEnd) * (raw - TAPER_END) / (1 - TAPER_END);
}

class SvfProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 1000, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -9600, maxValue: 9600, automationRate: "a-rate" },
            { name: "resonance", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "drive", defaultValue: 1, minValue: 0.5, maxValue: 20, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.osRate = sampleRate * OVERSAMPLE;
        this.inHistory = new Float64Array(2 * FIR_TAPS / OVERSAMPLE);
        this.inPos = 0;
        this.downHistory = [0, 1, 2, 3].map(() => new Float64Array(2 * FIR_TAPS));
        this.historyPos = 0;
        this.s1 = 0;
        this.s2 = 0;
        this.g = 0;
        this.twoR = Math.SQRT2;
        this.lp = 0;
        this.hp = 0;
        this.bp = 0;
        this.notch = 0;
        this.activeMask = 15;
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && typeof e.data.activeOutputs === "number") {
                const next = e.data.activeOutputs | 0;
                const added = next & ~this.activeMask;
                for (let o = 0; o < 4; o++) {
                    if (added & (1 << o)) this.downHistory[o].fill(0);
                }
                this.activeMask = next;
            }
        };
    }

    updateCoefficients(frequency, detune, resonance) {
        if (frequency === this.lastFrequency && detune === this.lastDetune
            && resonance === this.lastResonance) return;
        this.lastFrequency = frequency;
        this.lastDetune = detune;
        this.lastResonance = resonance;
        const nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        const cutoff = Math.min(nyquistGuard, Math.max(10, frequency * Math.pow(2, detune / 1200)));
        const raw = Math.min(1, Math.max(0, resonance));
        this.g = Math.tan(Math.PI * cutoff / this.osRate);
        this.twoR = dampingFromResonance(raw);
    }

    tick(x, drive) {
        const g = this.g;
        const twoR = this.twoR;
        const s1 = this.s1;
        const s2 = this.s2;
        const invH = drive / HEADROOM;
        const hOverD = HEADROOM / drive;
        const invDh = drive / DAMP_HEADROOM;
        const dhOverD = DAMP_HEADROOM / drive;

        const denomLin = 1 + g * (Math.max(0, twoR) + g);
        let y1 = (g * (x - s2) + s1) / denomLin;
        let y2 = s2 + g * y1;

        for (let iter = 0; iter < 2; iter++) {
            const ud = y1 * invDh;
            const ivd = 1 / Math.sqrt(1 + ud * ud);
            const damp = twoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
            const dDamp = twoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
            const hp = x - damp - y2;
            const u1 = hp * invH;
            const u2 = y1 * invH;
            const iv1 = 1 / Math.sqrt(1 + u1 * u1);
            const iv2 = 1 / Math.sqrt(1 + u2 * u2);
            const r1 = y1 - s1 - g * hOverD * u1 * iv1;
            const r2 = y2 - s2 - g * hOverD * u2 * iv2;
            const g1 = g * iv1 * iv1 * iv1;
            const g2 = g * iv2 * iv2 * iv2;
            const j11 = 1 + g1 * dDamp;
            const det = j11 + g1 * g2;
            y1 += (-r1 + g1 * r2) / det;
            y2 += (-g2 * r1 - j11 * r2) / det;
        }

        this.s1 = 2 * y1 - s1;
        this.s2 = 2 * y2 - s2;
        this.lp = y2;
        this.bp = y1;
        this.hp = x - twoR * y1 - y2;
        this.notch = x - twoR * y1;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0] && inputs[0][0];
        const outCount = Math.min(outputs.length, 4);
        const n = outputs[0][0].length;
        const { frequency, detune, resonance, drive } = parameters;
        const aRate = frequency.length > 1 || detune.length > 1 || resonance.length > 1;
        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        const hist = this.inHistory;
        const phaseLen = hist.length / 2;
        const down = this.downHistory;
        const mask = this.activeMask;
        const m0 = mask & 1;
        const m1 = mask & 2;
        const m2 = mask & 4;
        const m3 = mask & 8;

        for (let i = 0; i < n; i++) {
            if (aRate && i > 0) {
                this.updateCoefficients(
                    frequency[frequency.length > 1 ? i : 0],
                    detune[detune.length > 1 ? i : 0],
                    resonance[resonance.length > 1 ? i : 0]);
            }
            const d = drive[drive.length > 1 ? i : 0];
            this.inPos = this.inPos === phaseLen - 1 ? 0 : this.inPos + 1;
            hist[this.inPos] = hist[this.inPos + phaseLen] = input ? input[i] * OVERSAMPLE : 0;

            for (let p = 0; p < OVERSAMPLE; p++) {
                let xs = 0;
                for (let tap = p, j = this.inPos + phaseLen; tap < FIR_TAPS; tap += OVERSAMPLE, j--) {
                    xs += FIR[tap] * hist[j];
                }
                this.tick(xs, d);
                const pos = this.historyPos;
                if (m0) down[0][pos] = down[0][pos + FIR_TAPS] = this.lp;
                if (m1) down[1][pos] = down[1][pos + FIR_TAPS] = this.hp;
                if (m2) down[2][pos] = down[2][pos + FIR_TAPS] = this.bp;
                if (m3) down[3][pos] = down[3][pos + FIR_TAPS] = this.notch;
                this.historyPos = pos === FIR_TAPS - 1 ? 0 : pos + 1;
            }

            if (m0 && outCount > 0) outputs[0][0][i] = decimate(down[0], this.historyPos);
            if (m1 && outCount > 1) outputs[1][0][i] = decimate(down[1], this.historyPos);
            if (m2 && outCount > 2) outputs[2][0][i] = decimate(down[2], this.historyPos);
            if (m3 && outCount > 3) outputs[3][0][i] = decimate(down[3], this.historyPos);
        }
        return true;
    }
}

registerProcessor("svf-processor", SvfProcessor);
