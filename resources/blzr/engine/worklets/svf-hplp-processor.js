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

class StageTuning {
    constructor(nyquistGuard, piOverOsRate) {
        this.nyquistGuard = nyquistGuard;
        this.piOverOsRate = piOverOsRate;
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.lastCutoff = NaN;
        this.detuneRatio = 1;
        this.g = 0;
        this.twoR = Math.SQRT2;
        this.invDenomLin = 1;
    }

    update(frequency, detune, resonance) {
        let recomputeG = false;
        let moved = false;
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
                moved = true;
            }
        }
        if (resonance !== this.lastResonance) {
            this.lastResonance = resonance;
            this.twoR = dampingFromResonance(Math.min(1, Math.max(0, resonance)));
            moved = true;
        }
        if (moved) {
            this.invDenomLin = 1 / (1 + this.g * (Math.max(0, this.twoR) + this.g));
            return true;
        }
        return false;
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
        const nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        const piOverOsRate = Math.PI / (sampleRate * OVERSAMPLE);
        this.hpTuning = new StageTuning(nyquistGuard, piOverOsRate);
        this.lpTuning = new StageTuning(nyquistGuard, piOverOsRate);
        this.lastDrive = NaN;
        this.drive = 1;
        this.invH = 1 / HEADROOM;
        this.hOverD = HEADROOM;
        this.invDh = 1 / DAMP_HEADROOM;
        this.dhOverD = DAMP_HEADROOM;
        this.hs1 = 0;
        this.hs2 = 0;
        this.ls1 = 0;
        this.ls2 = 0;
        this.inHistory = new Float64Array(2 * UP_TAPS);
        this.inPos = 0;
        this.downHistory = new Float64Array(2 * FIR_TAPS);
        this.historyPos = 0;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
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
        const hpTuning = this.hpTuning;
        const lpTuning = this.lpTuning;
        const hist = this.inHistory;
        const down = this.downHistory;
        let inPos = this.inPos;
        let historyPos = this.historyPos;
        let hs1 = this.hs1;
        let hs2 = this.hs2;
        let ls1 = this.ls1;
        let ls2 = this.ls2;

        hpTuning.update(hpFrequency[0], hpDetune[0], hpResonance[0]);
        lpTuning.update(lpFrequency[0], lpDetune[0], lpResonance[0]);
        this.updateDrive(drive[0]);

        let hpG = hpTuning.g;
        let hpTwoR = hpTuning.twoR;
        let hpInvDenom = hpTuning.invDenomLin;
        let lpG = lpTuning.g;
        let lpTwoR = lpTuning.twoR;
        let lpInvDenom = lpTuning.invDenomLin;
        let drv = this.drive;
        let invH = this.invH;
        let invDh = this.invDh;
        let dhOverD = this.dhOverD;
        let hpGHOverD = hpG * this.hOverD;
        let lpGHOverD = lpG * this.hOverD;

        for (let i = 0; i < n; i++) {
            if (i > 0) {
                let hpDirty = false;
                let lpDirty = false;
                if (hpMoves && hpTuning.update(hpFrequency[i * hpfStep], hpDetune[i * hpdStep], hpResonance[i * hprStep])) {
                    hpG = hpTuning.g;
                    hpTwoR = hpTuning.twoR;
                    hpInvDenom = hpTuning.invDenomLin;
                    hpDirty = true;
                }
                if (lpMoves && lpTuning.update(lpFrequency[i * lpfStep], lpDetune[i * lpdStep], lpResonance[i * lprStep])) {
                    lpG = lpTuning.g;
                    lpTwoR = lpTuning.twoR;
                    lpInvDenom = lpTuning.invDenomLin;
                    lpDirty = true;
                }
                if (driveStep && this.updateDrive(drive[i])) {
                    drv = this.drive;
                    invH = this.invH;
                    invDh = this.invDh;
                    dhOverD = this.dhOverD;
                    hpDirty = true;
                    lpDirty = true;
                }
                if (hpDirty) hpGHOverD = hpG * this.hOverD;
                if (lpDirty) lpGHOverD = lpG * this.hOverD;
            }

            inPos = inPos === UP_TAPS - 1 ? 0 : inPos + 1;
            hist[inPos] = hist[inPos + UP_TAPS] = input ? input[i] : 0;
            const j = inPos + UP_TAPS;

            for (let p = 0; p < OVERSAMPLE; p++) {
                const x = p === 0 ? upsample(UP0, hist, j)
                    : p === 1 ? upsample(UP1, hist, j)
                    : p === 2 ? upsample(UP2, hist, j)
                    : upsample(UP3, hist, j);

                let y1 = (hpG * (x - hs2) + hs1) * hpInvDenom;
                let y2 = hs2 + hpG * y1;
                let ud = y1 * invDh;
                let ivd = 1 / Math.sqrt(1 + ud * ud);
                let damp = hpTwoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                let dDamp = hpTwoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                let u1 = (x - damp - y2) * invH;
                let u2 = y1 * invH;
                let iv1 = 1 / Math.sqrt(1 + u1 * u1);
                let iv2 = 1 / Math.sqrt(1 + u2 * u2);
                let r1 = y1 - hs1 - hpGHOverD * u1 * iv1;
                let r2 = y2 - hs2 - hpGHOverD * u2 * iv2;
                let g1 = hpG * iv1 * iv1 * iv1;
                let g2 = hpG * iv2 * iv2 * iv2;
                let j11 = 1 + g1 * dDamp;
                let invDet = 1 / (j11 + g1 * g2);
                let dy1 = (-r1 + g1 * r2) * invDet;
                let dy2 = (-g2 * r1 - j11 * r2) * invDet;
                y1 += dy1;
                y2 += dy2;
                if (drv * (Math.abs(dy1) + Math.abs(dy2)) > NEWTON_TOLERANCE) {
                    ud = y1 * invDh;
                    ivd = 1 / Math.sqrt(1 + ud * ud);
                    damp = hpTwoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                    dDamp = hpTwoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                    u1 = (x - damp - y2) * invH;
                    u2 = y1 * invH;
                    iv1 = 1 / Math.sqrt(1 + u1 * u1);
                    iv2 = 1 / Math.sqrt(1 + u2 * u2);
                    r1 = y1 - hs1 - hpGHOverD * u1 * iv1;
                    r2 = y2 - hs2 - hpGHOverD * u2 * iv2;
                    g1 = hpG * iv1 * iv1 * iv1;
                    g2 = hpG * iv2 * iv2 * iv2;
                    j11 = 1 + g1 * dDamp;
                    invDet = 1 / (j11 + g1 * g2);
                    y1 += (-r1 + g1 * r2) * invDet;
                    y2 += (-g2 * r1 - j11 * r2) * invDet;
                }
                hs1 = 2 * y1 - hs1;
                hs2 = 2 * y2 - hs2;
                const xLp = x - hpTwoR * y1 - y2;

                y1 = (lpG * (xLp - ls2) + ls1) * lpInvDenom;
                y2 = ls2 + lpG * y1;
                ud = y1 * invDh;
                ivd = 1 / Math.sqrt(1 + ud * ud);
                damp = lpTwoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                dDamp = lpTwoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                u1 = (xLp - damp - y2) * invH;
                u2 = y1 * invH;
                iv1 = 1 / Math.sqrt(1 + u1 * u1);
                iv2 = 1 / Math.sqrt(1 + u2 * u2);
                r1 = y1 - ls1 - lpGHOverD * u1 * iv1;
                r2 = y2 - ls2 - lpGHOverD * u2 * iv2;
                g1 = lpG * iv1 * iv1 * iv1;
                g2 = lpG * iv2 * iv2 * iv2;
                j11 = 1 + g1 * dDamp;
                invDet = 1 / (j11 + g1 * g2);
                dy1 = (-r1 + g1 * r2) * invDet;
                dy2 = (-g2 * r1 - j11 * r2) * invDet;
                y1 += dy1;
                y2 += dy2;
                if (drv * (Math.abs(dy1) + Math.abs(dy2)) > NEWTON_TOLERANCE) {
                    ud = y1 * invDh;
                    ivd = 1 / Math.sqrt(1 + ud * ud);
                    damp = lpTwoR * y1 + DAMP_LIMIT * (y1 - dhOverD * ud * ivd);
                    dDamp = lpTwoR + DAMP_LIMIT * (1 - ivd * ivd * ivd);
                    u1 = (xLp - damp - y2) * invH;
                    u2 = y1 * invH;
                    iv1 = 1 / Math.sqrt(1 + u1 * u1);
                    iv2 = 1 / Math.sqrt(1 + u2 * u2);
                    r1 = y1 - ls1 - lpGHOverD * u1 * iv1;
                    r2 = y2 - ls2 - lpGHOverD * u2 * iv2;
                    g1 = lpG * iv1 * iv1 * iv1;
                    g2 = lpG * iv2 * iv2 * iv2;
                    j11 = 1 + g1 * dDamp;
                    invDet = 1 / (j11 + g1 * g2);
                    y1 += (-r1 + g1 * r2) * invDet;
                    y2 += (-g2 * r1 - j11 * r2) * invDet;
                }
                ls1 = 2 * y1 - ls1;
                ls2 = 2 * y2 - ls2;

                down[historyPos] = down[historyPos + FIR_TAPS] = y2;
                historyPos = historyPos === FIR_TAPS - 1 ? 0 : historyPos + 1;
            }

            output[i] = decimate(down, historyPos);
        }

        this.inPos = inPos;
        this.historyPos = historyPos;
        this.hs1 = Math.abs(hs1) < FLUSH ? 0 : hs1;
        this.hs2 = Math.abs(hs2) < FLUSH ? 0 : hs2;
        this.ls1 = Math.abs(ls1) < FLUSH ? 0 : ls1;
        this.ls2 = Math.abs(ls2) < FLUSH ? 0 : ls2;
        return true;
    }
}

registerProcessor("svf-hplp-processor", SvfHpLpProcessor);
