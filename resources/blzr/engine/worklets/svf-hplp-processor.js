/**
 * Series highpass then lowpass of two state variable filters in one processor,
 * as in the Yamaha CS-80 dual VCF: one 4x upsampling, the highpass output of
 * the first stage feeding the second stage at the oversampled rate, and one
 * 4x decimation of the lowpass output. The stages share a signal path and a
 * drive; frequency, detune and resonance are independent per stage.
 *
 * Each stage is the two-pole ZDF/TPT state variable filter of svf-processor:
 * saturating integrators (headroom 2) with cubic feedback damping, solved by
 * Newton iteration started from the linear solution, the second iteration
 * running only while the first still moved the state by more than 1e-4 in
 * drive-scaled units. Resampling uses a 64-tap Blackman windowed-sinc FIR
 * (cutoff 0.45 of the base Nyquist, polyphase on the way up, symmetric on the
 * way down).
 *
 * Input 0: signal. Output 0: highpass into lowpass.
 * Parameters (a-rate): hpFrequency, lpFrequency (Hz), hpDetune, lpDetune
 * (cents), hpResonance, lpResonance (0..1), drive (0.5..20, both stages).
 * Messages: { stop: true } ends the processor.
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
    for (let i = 0, j = start, k = start + FIR_TAPS - 1; i < FIR_TAPS / 2; i++, j++, k--) {
        sum += FIR_HALF[i] * (history[j] + history[k]);
    }
    return sum;
}

function tanPade(x) {
    const x2 = x * x;
    return x * (105 - 10 * x2) / (105 - x2 * (45 - x2));
}

function dampingFromResonance(raw) {
    if (raw <= TAPER_END) return Math.SQRT2 * Math.pow(10, -TAPER_DB * raw / 20);
    const atEnd = Math.SQRT2 * Math.pow(10, -TAPER_DB * TAPER_END / 20);
    return atEnd + (SELF_OSC_DAMP - atEnd) * (raw - TAPER_END) / (1 - TAPER_END);
}

class Stage {
    constructor() {
        this.nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        this.piOverOsRate = Math.PI / (sampleRate * OVERSAMPLE);
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.lastCutoff = NaN;
        this.lastDrive = NaN;
        this.detuneRatio = 1;
        this.g = 0;
        this.twoR = Math.SQRT2;
        this.invDenomLin = 1;
        this.drive = 1;
        this.invH = 1 / HEADROOM;
        this.hOverD = HEADROOM;
        this.invDh = 1 / DAMP_HEADROOM;
        this.dhOverD = DAMP_HEADROOM;
        this.s1 = 0;
        this.s2 = 0;
        this.hp = 0;
        this.lp = 0;
    }

    updateCoefficients(frequency, detune, resonance) {
        let moved = false;
        if (detune !== this.lastDetune) {
            this.lastDetune = detune;
            this.detuneRatio = Math.exp(detune * CENTS_TO_NEPER);
            this.lastFrequency = NaN;
        }
        if (frequency !== this.lastFrequency) {
            this.lastFrequency = frequency;
            const cutoff = Math.min(this.nyquistGuard, Math.max(10, frequency * this.detuneRatio));
            if (cutoff !== this.lastCutoff) {
                this.lastCutoff = cutoff;
                this.g = tanPade(this.piOverOsRate * cutoff);
                moved = true;
            }
        }
        if (resonance !== this.lastResonance) {
            this.lastResonance = resonance;
            this.twoR = dampingFromResonance(Math.min(1, Math.max(0, resonance)));
            moved = true;
        }
        if (moved) this.invDenomLin = 1 / (1 + this.g * (Math.max(0, this.twoR) + this.g));
    }

    updateDrive(drive) {
        if (drive === this.lastDrive) return;
        this.lastDrive = drive;
        this.drive = drive;
        this.invH = drive / HEADROOM;
        this.hOverD = HEADROOM / drive;
        this.invDh = drive / DAMP_HEADROOM;
        this.dhOverD = DAMP_HEADROOM / drive;
    }

    step(x) {
        const g = this.g;
        const twoR = this.twoR;
        const s1 = this.s1;
        const s2 = this.s2;
        const drive = this.drive;
        const invH = this.invH;
        const invDh = this.invDh;
        const dhOverD = this.dhOverD;
        const gHOverD = g * this.hOverD;

        let y1 = (g * (x - s2) + s1) * this.invDenomLin;
        let y2 = s2 + g * y1;
        for (let iter = 0; ; iter++) {
            const ud = y1 * invDh;
            const ivd = 1 / Math.sqrt(1 + ud * ud);
            const damp = twoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
            const dDamp = twoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
            const u1 = (x - damp - y2) * invH;
            const u2 = y1 * invH;
            const iv1 = 1 / Math.sqrt(1 + u1 * u1);
            const iv2 = 1 / Math.sqrt(1 + u2 * u2);
            const r1 = y1 - s1 - gHOverD * u1 * iv1;
            const r2 = y2 - s2 - gHOverD * u2 * iv2;
            const g1 = g * iv1 * iv1 * iv1;
            const g2 = g * iv2 * iv2 * iv2;
            const j11 = 1 + g1 * dDamp;
            const invDet = 1 / (j11 + g1 * g2);
            const dy1 = (-r1 + g1 * r2) * invDet;
            const dy2 = (-g2 * r1 - j11 * r2) * invDet;
            y1 += dy1;
            y2 += dy2;
            if (iter === 1 || drive * (Math.abs(dy1) + Math.abs(dy2)) <= NEWTON_TOLERANCE) break;
        }
        this.s1 = 2 * y1 - s1;
        this.s2 = 2 * y2 - s2;
        this.lp = y2;
        this.hp = x - twoR * y1 - y2;
    }

    flush() {
        if (Math.abs(this.s1) < FLUSH) this.s1 = 0;
        if (Math.abs(this.s2) < FLUSH) this.s2 = 0;
    }
}

class SvfHpLpProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "hpFrequency", defaultValue: 100, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "hpDetune", defaultValue: 0, minValue: -9600, maxValue: 9600, automationRate: "a-rate" },
            { name: "hpResonance", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "lpFrequency", defaultValue: 1000, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "lpDetune", defaultValue: 0, minValue: -9600, maxValue: 9600, automationRate: "a-rate" },
            { name: "lpResonance", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "drive", defaultValue: 1, minValue: 0.5, maxValue: 20, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.highpass = new Stage();
        this.lowpass = new Stage();
        this.inHistory = new Float64Array(2 * UP_TAPS);
        this.inPos = 0;
        this.downHistory = new Float64Array(2 * FIR_TAPS);
        this.historyPos = 0;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const output = outputs[0]?.[0];
        if (!output) return true;
        const n = output.length;
        const { hpFrequency, hpDetune, hpResonance, lpFrequency, lpDetune, lpResonance, drive } = parameters;
        const hpfStep = hpFrequency.length > 1 ? 1 : 0;
        const hpdStep = hpDetune.length > 1 ? 1 : 0;
        const hprStep = hpResonance.length > 1 ? 1 : 0;
        const lpfStep = lpFrequency.length > 1 ? 1 : 0;
        const lpdStep = lpDetune.length > 1 ? 1 : 0;
        const lprStep = lpResonance.length > 1 ? 1 : 0;
        const driveStep = drive.length > 1 ? 1 : 0;
        const hpMoves = (hpfStep | hpdStep | hprStep) !== 0;
        const lpMoves = (lpfStep | lpdStep | lprStep) !== 0;
        const hpStage = this.highpass;
        const lpStage = this.lowpass;
        const hist = this.inHistory;
        const down = this.downHistory;
        let inPos = this.inPos;
        let historyPos = this.historyPos;

        hpStage.updateCoefficients(hpFrequency[0], hpDetune[0], hpResonance[0]);
        lpStage.updateCoefficients(lpFrequency[0], lpDetune[0], lpResonance[0]);
        hpStage.updateDrive(drive[0]);
        lpStage.updateDrive(drive[0]);

        for (let i = 0; i < n; i++) {
            if (i > 0) {
                if (hpMoves) hpStage.updateCoefficients(hpFrequency[i * hpfStep], hpDetune[i * hpdStep], hpResonance[i * hprStep]);
                if (lpMoves) lpStage.updateCoefficients(lpFrequency[i * lpfStep], lpDetune[i * lpdStep], lpResonance[i * lprStep]);
                if (driveStep) {
                    hpStage.updateDrive(drive[i]);
                    lpStage.updateDrive(drive[i]);
                }
            }
            inPos = inPos === UP_TAPS - 1 ? 0 : inPos + 1;
            hist[inPos] = hist[inPos + UP_TAPS] = input ? input[i] : 0;
            const j = inPos + UP_TAPS;

            for (let p = 0; p < OVERSAMPLE; p++) {
                const x = p === 0 ? upsample(UP0, hist, j)
                    : p === 1 ? upsample(UP1, hist, j)
                    : p === 2 ? upsample(UP2, hist, j)
                    : upsample(UP3, hist, j);
                hpStage.step(x);
                lpStage.step(hpStage.hp);
                down[historyPos] = down[historyPos + FIR_TAPS] = lpStage.lp;
                historyPos = historyPos === FIR_TAPS - 1 ? 0 : historyPos + 1;
            }

            output[i] = decimate(down, historyPos);
        }

        this.inPos = inPos;
        this.historyPos = historyPos;
        hpStage.flush();
        lpStage.flush();
        return true;
    }
}

registerProcessor("svf-hplp-processor", SvfHpLpProcessor);
