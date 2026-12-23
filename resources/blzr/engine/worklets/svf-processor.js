/**
 * Two-pole state variable filter (ZDF/TPT) with LP, HP, BP and notch outputs
 * computed together, run at 4x the context rate behind a 64-tap Blackman
 * windowed-sinc FIR (cutoff 0.45 of the base Nyquist, polyphase on the way up,
 * symmetric on the way down). Both integrators saturate inside the loop
 * (algebraic sigmoid with headroom 2) and the feedback has a cubic damping
 * term, so the resonance peak compresses with level and `hp` and `notch` stay
 * transient-free under drive changes. Drive works as sat(drive * x) / drive,
 * so it changes the distortion, not the small-signal level.
 *
 * The implicit nonlinear step is solved by Newton iteration started from the
 * linear solution; the second iteration runs only while the first still moved
 * the state by more than 1e-4 in drive-scaled units, which keeps the solver
 * invariant to input scale.
 *
 * Input 0: signal. Outputs 0..3: lp, hp, bp, notch.
 * Parameters (a-rate): frequency (Hz), detune (cents), resonance (0..1),
 * drive (0.5..20).
 * Messages: { stop: true } ends the processor; { activeOutputs: mask } selects
 * the outputs to decimate (bit k is output k, default 0b1111).
 */
const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const UP_TAPS = FIR_TAPS / OVERSAMPLE;
const HEADROOM = 2;
const DAMP_HEADROOM = 0.5;
const DAMP_LIMIT = 0.5;
const TAPER_DB = 40;
const TAPER_END = 0.97;
const SELF_OSC_DAMP = -0.04;
const AT_END = Math.SQRT2 * Math.pow(10, -TAPER_DB * TAPER_END / 20);
const NEWTON_TOLERANCE = 1e-4;
const FLUSH = 1e-30;
const CENTS_TO_NEPER = Math.LN2 / 1200;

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
const FIR_HALF = FIR.slice(0, FIR_TAPS / 2);
const UP0 = Float64Array.from({ length: UP_TAPS }, (_, m) => FIR[4 * m] * OVERSAMPLE);
const UP1 = Float64Array.from({ length: UP_TAPS }, (_, m) => FIR[4 * m + 1] * OVERSAMPLE);
const UP2 = Float64Array.from({ length: UP_TAPS }, (_, m) => FIR[4 * m + 2] * OVERSAMPLE);
const UP3 = Float64Array.from({ length: UP_TAPS }, (_, m) => FIR[4 * m + 3] * OVERSAMPLE);

function upsample(up, h, j) {
    return up[0] * h[j] + up[1] * h[j - 1] + up[2] * h[j - 2] + up[3] * h[j - 3]
        + up[4] * h[j - 4] + up[5] * h[j - 5] + up[6] * h[j - 6] + up[7] * h[j - 7]
        + up[8] * h[j - 8] + up[9] * h[j - 9] + up[10] * h[j - 10] + up[11] * h[j - 11]
        + up[12] * h[j - 12] + up[13] * h[j - 13] + up[14] * h[j - 14] + up[15] * h[j - 15];
}

function decimate(history, start) {
    let sum = 0;
    let j = start;
    let k = start + FIR_TAPS - 1;
    for (let i = 0; i < 32; i += 4) {
        sum += FIR_HALF[i] * (history[j] + history[k])
             + FIR_HALF[i + 1] * (history[j + 1] + history[k - 1])
             + FIR_HALF[i + 2] * (history[j + 2] + history[k - 2])
             + FIR_HALF[i + 3] * (history[j + 3] + history[k - 3]);
        j += 4;
        k -= 4;
    }
    return sum;
}

function tanPade(x) {
    const x2 = x * x;
    return x * (105 - 10 * x2) / (105 - x2 * (45 - x2));
}

function dampingFromResonance(raw) {
    if (raw <= TAPER_END) return Math.SQRT2 * Math.pow(10, -TAPER_DB * raw / 20);
    return AT_END + (SELF_OSC_DAMP - AT_END) * (raw - TAPER_END) / (1 - TAPER_END);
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
        this.nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        this.piOverOsRate = Math.PI / (sampleRate * OVERSAMPLE);
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.lastDrive = NaN;
        this.lastCutoff = NaN;
        this.detuneRatio = 1;
        this.g = 0;
        this.twoR = Math.SQRT2;
        this.invDenomLin = 1;
        this.drive = 1;
        this.invH = 1 / HEADROOM;
        this.hOverD = HEADROOM;
        this.invDh = 1 / DAMP_HEADROOM;
        this.dhOverD = DAMP_HEADROOM;
        this.inHistory = new Float64Array(2 * UP_TAPS);
        this.inPos = 0;
        this.downHistory = [0, 1, 2, 3].map(() => new Float64Array(2 * FIR_TAPS));
        this.historyPos = 0;
        this.s1 = 0;
        this.s2 = 0;
        this.activeMask = 15;
        this.port.onmessage = (e) => {
            if (!e.data) return;
            if (e.data.stop) { this.stopped = true; return; }
            if (typeof e.data.activeOutputs === "number") {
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
        let recomputeG = false;
        let recomputeDamping = false;
        if (detune !== this.lastDetune) {
            this.lastDetune = detune;
            this.detuneRatio = Math.exp(detune * CENTS_TO_NEPER);
            recomputeG = true;
        }
        if (frequency !== this.lastFrequency) {
            this.lastFrequency = frequency;
            recomputeG = true;
        }
        if (recomputeG) {
            const cutoff = Math.min(this.nyquistGuard, Math.max(10, frequency * this.detuneRatio));
            if (cutoff !== this.lastCutoff) {
                this.lastCutoff = cutoff;
                this.g = tanPade(this.piOverOsRate * cutoff);
                recomputeDamping = true;
            }
        }
        if (resonance !== this.lastResonance) {
            this.lastResonance = resonance;
            this.twoR = dampingFromResonance(Math.min(1, Math.max(0, resonance)));
            recomputeDamping = true;
        }
        if (recomputeDamping) {
            this.invDenomLin = 1 / (1 + this.g * (Math.max(0, this.twoR) + this.g));
            return true;
        }
        return false;
    }

    updateDrive(drive) {
        if (drive === this.lastDrive) return false;
        this.lastDrive = drive;
        this.drive = drive;
        this.invH = drive / HEADROOM;
        this.hOverD = HEADROOM / drive;
        this.invDh = drive / DAMP_HEADROOM;
        this.dhOverD = DAMP_HEADROOM / drive;
        return true;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const out0 = outputs[0]?.[0];
        if (!out0) return true;
        const out1 = outputs[1]?.[0];
        const out2 = outputs[2]?.[0];
        const out3 = outputs[3]?.[0];
        const n = out0.length;
        const { frequency, detune, resonance, drive } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const rStep = resonance.length > 1 ? 1 : 0;
        const driveStep = drive.length > 1 ? 1 : 0;
        const coefficientsMove = (fStep | dStep | rStep) !== 0;
        const hist = this.inHistory;
        const down0 = this.downHistory[0], down1 = this.downHistory[1];
        const down2 = this.downHistory[2], down3 = this.downHistory[3];
        const mask = this.activeMask;
        const m0 = (mask & 1) !== 0;
        const m1 = (mask & 2) !== 0 && out1 !== undefined;
        const m2 = (mask & 4) !== 0 && out2 !== undefined;
        const m3 = (mask & 8) !== 0 && out3 !== undefined;
        let inPos = this.inPos;
        let historyPos = this.historyPos;
        let s1 = this.s1;
        let s2 = this.s2;

        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        this.updateDrive(drive[0]);
        let g = this.g;
        let twoR = this.twoR;
        let invDenomLin = this.invDenomLin;
        let drv = this.drive;
        let invH = this.invH;
        let invDh = this.invDh;
        let dhOverD = this.dhOverD;
        let gHOverD = g * this.hOverD;

        for (let i = 0; i < n; i++) {
            if (i > 0) {
                let dirty = false;
                if (coefficientsMove && this.updateCoefficients(frequency[i * fStep], detune[i * dStep], resonance[i * rStep])) {
                    g = this.g;
                    twoR = this.twoR;
                    invDenomLin = this.invDenomLin;
                    dirty = true;
                }
                if (driveStep && this.updateDrive(drive[i])) {
                    drv = this.drive;
                    invH = this.invH;
                    invDh = this.invDh;
                    dhOverD = this.dhOverD;
                    dirty = true;
                }
                if (dirty) gHOverD = g * this.hOverD;
            }

            inPos = inPos === UP_TAPS - 1 ? 0 : inPos + 1;
            hist[inPos] = hist[inPos + UP_TAPS] = input ? input[i] : 0;
            const j = inPos + UP_TAPS;

            for (let p = 0; p < OVERSAMPLE; p++) {
                const x = p === 0 ? upsample(UP0, hist, j)
                    : p === 1 ? upsample(UP1, hist, j)
                    : p === 2 ? upsample(UP2, hist, j)
                    : upsample(UP3, hist, j);

                let y1 = (g * (x - s2) + s1) * invDenomLin;
                let y2 = s2 + g * y1;

                let ud = y1 * invDh;
                let ivd = 1 / Math.sqrt(1 + ud * ud);
                let damp = twoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                let dDamp = twoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                let u1 = (x - damp - y2) * invH;
                let u2 = y1 * invH;
                let iv1 = 1 / Math.sqrt(1 + u1 * u1);
                let iv2 = 1 / Math.sqrt(1 + u2 * u2);
                let r1 = y1 - s1 - gHOverD * u1 * iv1;
                let r2 = y2 - s2 - gHOverD * u2 * iv2;
                let g1 = g * iv1 * iv1 * iv1;
                let g2 = g * iv2 * iv2 * iv2;
                let j11 = 1 + g1 * dDamp;
                let invDet = 1 / (j11 + g1 * g2);
                const dy1 = (-r1 + g1 * r2) * invDet;
                const dy2 = (-g2 * r1 - j11 * r2) * invDet;
                y1 += dy1;
                y2 += dy2;

                if (drv * (Math.abs(dy1) + Math.abs(dy2)) > NEWTON_TOLERANCE) {
                    ud = y1 * invDh;
                    ivd = 1 / Math.sqrt(1 + ud * ud);
                    damp = twoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                    dDamp = twoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                    u1 = (x - damp - y2) * invH;
                    u2 = y1 * invH;
                    iv1 = 1 / Math.sqrt(1 + u1 * u1);
                    iv2 = 1 / Math.sqrt(1 + u2 * u2);
                    r1 = y1 - s1 - gHOverD * u1 * iv1;
                    r2 = y2 - s2 - gHOverD * u2 * iv2;
                    g1 = g * iv1 * iv1 * iv1;
                    g2 = g * iv2 * iv2 * iv2;
                    j11 = 1 + g1 * dDamp;
                    invDet = 1 / (j11 + g1 * g2);
                    y1 += (-r1 + g1 * r2) * invDet;
                    y2 += (-g2 * r1 - j11 * r2) * invDet;
                }

                s1 = 2 * y1 - s1;
                s2 = 2 * y2 - s2;

                if (m0) down0[historyPos] = down0[historyPos + FIR_TAPS] = y2;
                if (m1) down1[historyPos] = down1[historyPos + FIR_TAPS] = x - twoR * y1 - y2;
                if (m2) down2[historyPos] = down2[historyPos + FIR_TAPS] = y1;
                if (m3) down3[historyPos] = down3[historyPos + FIR_TAPS] = x - twoR * y1;
                historyPos = historyPos === FIR_TAPS - 1 ? 0 : historyPos + 1;
            }

            if (m0) out0[i] = decimate(down0, historyPos);
            if (m1) out1[i] = decimate(down1, historyPos);
            if (m2) out2[i] = decimate(down2, historyPos);
            if (m3) out3[i] = decimate(down3, historyPos);
        }

        this.inPos = inPos;
        this.historyPos = historyPos;
        this.s1 = Math.abs(s1) < FLUSH ? 0 : s1;
        this.s2 = Math.abs(s2) < FLUSH ? 0 : s2;
        return true;
    }
}

registerProcessor("svf-processor", SvfProcessor);
