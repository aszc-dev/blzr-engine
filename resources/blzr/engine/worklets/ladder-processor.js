/**
 * Four-pole ladder lowpass in three flavours, run at 4x the context rate behind
 * a 64-tap Blackman windowed-sinc FIR (polyphase on the way up, symmetric on
 * the way down) with an odd saturator at the summing point, so the resonance
 * peak compresses as input level rises. Drive works as sat(drive * x) / drive,
 * so it changes the distortion, not the small-signal level.
 *
 * "diode": T. Stinchcombe's coupled TB-303 diode ladder (C1 = C/2,
 * denominator 0.5 s^4 + 4 s^3 + 10 s^2 + 8 s + 1, oscillation threshold k = 17
 * at w = sqrt(2) w0), discretised by trapezoidal integration (ZDF/TPT) with a
 * 10 Hz coupling-capacitor highpass in the feedback path, uncompensated.
 * "transistor": uncoupled four-pole ladder after Open303 LP_24 (MIT, Robin
 * Schmidt); resonance raises the peak evenly, TAPER_DB per unit.
 * "ota": four-stage buffered OTA ladder (IR3109 / CEM3320), ZDF/TPT with a
 * sigmoid per stage and a saturating feedback VCA, cutoff up to 36 kHz. Its
 * implicit step is solved by Newton iteration started from the linear
 * solution; the second iteration runs only while the first still moved the
 * state by more than 1e-4 in drive-scaled units.
 *
 * Input 0: signal. Outputs 0..3: the four-pole lowpass and the 1-, 2- and
 * 3-pole taps, each scaled to unit DC gain.
 * Parameters (a-rate): frequency (Hz), detune (cents), resonance (0..1),
 * drive (0.5..20).
 * Options: processorOptions.mode, "diode" (default), "transistor" or "ota".
 * Messages: { stop: true } ends the processor; { mode } switches the flavour
 * and clears its state; { activeOutputs: mask } selects the outputs to
 * decimate (bit k is output k, default 0b1111).
 */
const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const UP_TAPS = FIR_TAPS / OVERSAMPLE;
const HEADROOM = 2;
const OTA_FB_HEADROOM = 0.5;
const SELF_OSCILLATION_MARGIN = 1.03;
const TAPER_DB = 50;
const TAPER_END = 0.97;
const DIODE_MAX_K = 16.5;
const OTA_MAX_CUTOFF_HZ = 36000;
const NEWTON_TOLERANCE = 1e-4;
const FLUSH = 1e-30;
const CENTS_TO_NEPER = Math.LN2 / 1200;
const PADE_LIMIT = 0.4;
const DIODE = 0, TRANSISTOR = 1, OTA = 2;
const MODES = { diode: DIODE, transistor: TRANSISTOR, ota: OTA };
const FEEDBACK_HIGHPASS_HZ = [10, 0, 0];
const TAP_DC_GAIN = [[4, 3, 2], [1, 1, 1], [1, 1, 1]];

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

function tanFast(x) {
    if (x > PADE_LIMIT) return Math.tan(x);
    const x2 = x * x;
    return x * (105 - 10 * x2) / (105 - x2 * (45 - x2));
}

function saturate(x) {
    if (x > 3) return 1;
    if (x < -3) return -1;
    const x2 = x * x;
    return x * (27 + x2) / (27 + 9 * x2);
}

function dSaturate(x) {
    if (x >= 3 || x <= -3) return 0;
    const x2 = x * x;
    const d = 27 + 9 * x2;
    return 27 * (27 - 7 * x2) / (d * d);
}

function skewResonance(raw) {
    return (1 - Math.exp(-3 * raw)) / (1 - Math.exp(-3));
}

function transistorFeedback(raw) {
    if (raw <= TAPER_END) return 1 - Math.pow(10, -TAPER_DB * raw / 20);
    const atEnd = 1 - Math.pow(10, -TAPER_DB * TAPER_END / 20);
    return atEnd + (SELF_OSCILLATION_MARGIN - atEnd) * (raw - TAPER_END) / (1 - TAPER_END);
}

function stageCoefficient(wc) {
    const wc2 = wc * wc;
    let t = wc2 * -1.341281325101042e-02 + 8.168739417977708e-02 * wc - 2.365036766021623e-01;
    t = wc2 * t + 4.439739664918068e-01 * wc - 6.297350825423579e-01;
    t = wc2 * t + 7.529691648678890e-01 * wc - 8.249882473764324e-01;
    t = wc2 * t + 8.736418933533319e-01 * wc - 9.164580250284832e-01;
    t = wc2 * t + 9.583192455599817e-01 * wc - 9.999994950291231e-01;
    return wc2 * t + 9.999999927726119e-01 * wc - 9.999999999857464e-01;
}

function feedbackScale(wc) {
    const wc2 = wc * wc;
    let t = wc2 * -4.554677015609929e-05 - 2.022131730719448e-05 * wc + 2.784706718370008e-03;
    t = wc2 * t + 2.079921151733780e-03 * wc - 8.333236384240325e-02;
    t = wc2 * t - 1.666668203490468e-01 * wc + 1.000000012124230e+00;
    return wc2 * t + 3.999999999650040e+00 * wc + 4.000000000000113e+00;
}

class LadderProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 1000, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -9600, maxValue: 9600, automationRate: "a-rate" },
            { name: "resonance", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "drive", defaultValue: 1, minValue: 0.5, maxValue: 20, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        this.mode = DIODE;
        this.osRate = sampleRate * OVERSAMPLE;
        this.piOverOsRate = Math.PI / this.osRate;
        this.twoPiOverOsRate = 2 * Math.PI / this.osRate;
        this.fixedCeiling = Math.min(20000, 0.45 * sampleRate);
        this.ceiling = this.fixedCeiling;
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.lastCutoff = NaN;
        this.lastDrive = NaN;
        this.detuneRatio = 1;
        this.inHistory = new Float64Array(2 * UP_TAPS);
        this.inPos = 0;
        this.downHistory = [0, 1, 2, 3].map(() => new Float64Array(2 * FIR_TAPS));
        this.historyPos = 0;
        this.s1 = 0;
        this.s2 = 0;
        this.s3 = 0;
        this.s4 = 0;
        this.y1 = 0;
        this.y2 = 0;
        this.y3 = 0;
        this.y4 = 0;
        this.hpG = 0;
        this.hpGain = 1;
        this.hpS = 0;
        this.g = 0;
        this.k = 0;
        this.invD1 = 0;
        this.invD2 = 0;
        this.invD3 = 0;
        this.invD4 = 0;
        this.da1 = 0;
        this.da2 = 0;
        this.da3 = 0;
        this.da4 = 0;
        this.G4 = 0;
        this.kHp = 0;
        this.diodeK = 0;
        this.otaG = 0;
        this.otaInv1pG = 1;
        this.otaG4 = 0;
        this.otaInv1pKG4 = 1;
        this.a1 = 0;
        this.feedbackScale = 0;
        this.transistorFeedback = 0;
        this.drive = 1;
        this.invH = 1 / HEADROOM;
        this.hOverD = HEADROOM;
        this.invFbH = 1 / OTA_FB_HEADROOM;
        this.fbHOverD = OTA_FB_HEADROOM;
        this.tapScale1 = 1;
        this.tapScale2 = 1;
        this.tapScale3 = 1;
        this.activeMask = 15;
        this.setMode(options?.processorOptions?.mode || "diode");
        this.port.onmessage = (e) => {
            if (!e.data) return;
            if (e.data.stop) { this.stopped = true; return; }
            if (e.data.mode) this.setMode(e.data.mode);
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

    setMode(name) {
        if (!(name in MODES)) return;
        const mode = MODES[name];
        this.mode = mode;
        this.ceiling = mode === OTA ? OTA_MAX_CUTOFF_HZ : this.fixedCeiling;
        this.lastFrequency = NaN;
        this.lastCutoff = NaN;
        this.lastResonance = NaN;
        this.tapScale1 = 1 / TAP_DC_GAIN[mode][0];
        this.tapScale2 = 1 / TAP_DC_GAIN[mode][1];
        this.tapScale3 = 1 / TAP_DC_GAIN[mode][2];
        const fc = FEEDBACK_HIGHPASS_HZ[mode];
        this.hpG = fc > 0 ? Math.tan(Math.PI * fc / this.osRate) : 0;
        this.hpGain = 1 / (1 + this.hpG);
        this.s1 = this.s2 = this.s3 = this.s4 = 0;
        this.y1 = this.y2 = this.y3 = this.y4 = 0;
        this.hpS = 0;
    }

    updateCoefficients(frequency, detune, resonance) {
        let cutoffMoved = false;
        let resonanceMoved = false;
        if (detune !== this.lastDetune) {
            this.lastDetune = detune;
            this.detuneRatio = Math.exp(detune * CENTS_TO_NEPER);
            this.lastFrequency = NaN;
        }
        if (frequency !== this.lastFrequency) {
            this.lastFrequency = frequency;
            const cutoff = Math.min(this.ceiling, Math.max(10, frequency * this.detuneRatio));
            if (cutoff !== this.lastCutoff) {
                this.lastCutoff = cutoff;
                this.setCutoff(cutoff);
                cutoffMoved = true;
            }
        }
        if (resonance !== this.lastResonance) {
            this.lastResonance = resonance;
            this.setResonance(Math.min(1, Math.max(0, resonance)));
            resonanceMoved = true;
        }
        if (cutoffMoved || resonanceMoved) this.combine();
    }

    setCutoff(cutoff) {
        const mode = this.mode;
        if (mode === DIODE) {
            const g = tanFast(this.piOverOsRate * cutoff) * Math.SQRT1_2;
            const invD4 = 1 / (1 + 2 * g);
            const a4 = g * invD4;
            const invD3 = 1 / (1 + 2 * g - g * a4);
            const a3 = g * invD3;
            const invD2 = 1 / (1 + 2 * g - g * a3);
            const a2 = g * invD2;
            const invD1 = 1 / (1 + 2 * g - 2 * g * a2);
            const a1 = 2 * g * invD1;
            this.g = g;
            this.invD4 = invD4;
            this.invD3 = invD3;
            this.invD2 = invD2;
            this.invD1 = invD1;
            this.da4 = a4;
            this.da3 = a3;
            this.da2 = a2;
            this.da1 = a1;
            this.G4 = a1 * a2 * a3 * a4;
        } else if (mode === OTA) {
            const g = tanFast(this.piOverOsRate * cutoff);
            const inv1pG = 1 / (1 + g);
            const G = g * inv1pG;
            this.g = g;
            this.otaG = G;
            this.otaInv1pG = inv1pG;
            this.otaG4 = G * G * G * G;
        } else {
            const wc = this.twoPiOverOsRate * cutoff;
            this.a1 = stageCoefficient(wc);
            this.feedbackScale = feedbackScale(wc);
        }
    }

    setResonance(raw) {
        const mode = this.mode;
        if (mode === DIODE) this.diodeK = DIODE_MAX_K * skewResonance(raw);
        else this.transistorFeedback = transistorFeedback(raw);
    }

    combine() {
        const mode = this.mode;
        if (mode === DIODE) {
            this.k = this.diodeK;
            this.kHp = this.diodeK * this.hpGain;
        } else if (mode === OTA) {
            this.k = 4 * this.transistorFeedback;
            this.otaInv1pKG4 = 1 / (1 + this.k * this.otaG4);
        } else {
            this.k = this.transistorFeedback * this.feedbackScale;
        }
    }

    updateDrive(drive) {
        if (drive === this.lastDrive) return;
        this.lastDrive = drive;
        this.drive = drive;
        this.invH = drive / HEADROOM;
        this.hOverD = HEADROOM / drive;
        this.invFbH = drive / OTA_FB_HEADROOM;
        this.fbHOverD = OTA_FB_HEADROOM / drive;
    }

    tickDiode(x) {
        const g = this.g;
        const hpGain = this.hpGain;
        const b4 = this.s4 * this.invD4;
        const b3 = (this.s3 + g * b4) * this.invD3;
        const b2 = (this.s2 + g * b3) * this.invD2;
        const b1 = (this.s1 + 2 * g * b2) * this.invD1;
        const S4 = b4 + this.da4 * (b3 + this.da3 * (b2 + this.da2 * b1));
        const kHp = this.kHp;
        const uLin = x - kHp * (S4 - this.hpS);
        const K = kHp * this.G4;
        const invH = this.invH;
        const hOverD = this.hOverD;
        let u = uLin / (1 + K);
        let su = u * invH;
        const du = (u + K * hOverD * saturate(su) - uLin) / (1 + K * dSaturate(su));
        u -= du;
        if (this.drive * Math.abs(du) > NEWTON_TOLERANCE) {
            su = u * invH;
            u -= (u + K * hOverD * saturate(su) - uLin) / (1 + K * dSaturate(su));
        }
        const y0 = hOverD * saturate(u * invH);
        const y1 = this.da1 * y0 + b1;
        const y2 = this.da2 * y1 + b2;
        const y3 = this.da3 * y2 + b3;
        const y4 = this.da4 * y3 + b4;
        const hp = hpGain * (y4 - this.hpS);
        this.s1 = 2 * y1 - this.s1;
        this.s2 = 2 * y2 - this.s2;
        this.s3 = 2 * y3 - this.s3;
        this.s4 = 2 * y4 - this.s4;
        this.hpS += 2 * this.hpG * hp;
        this.y1 = y1;
        this.y2 = y2;
        this.y3 = y3;
        this.y4 = y4;
    }

    tickTransistor(x) {
        const y0 = this.hOverD * saturate(this.invH * (x - this.k * this.y4));
        const a1 = this.a1;
        const y1 = y0 + a1 * (y0 - this.y1);
        const y2 = y1 + a1 * (y1 - this.y2);
        const y3 = y2 + a1 * (y2 - this.y3);
        const y4 = y3 + a1 * (y3 - this.y4);
        this.y1 = y1;
        this.y2 = y2;
        this.y3 = y3;
        this.y4 = y4;
    }

    tickOta(x) {
        const g = this.g;
        const G = this.otaG;
        const inv1pG = this.otaInv1pG;
        const k = this.k;
        const drive = this.drive;
        const s1 = this.s1, s2 = this.s2, s3 = this.s3, s4 = this.s4;
        const S1 = s1 * inv1pG;
        const S2 = s2 * inv1pG;
        const S3 = s3 * inv1pG;
        const S4 = s4 * inv1pG;
        const S = G * (G * (G * S1 + S2) + S3) + S4;
        let y4 = (this.otaG4 * x + S) * this.otaInv1pKG4;
        let y1 = G * (x - k * y4) + S1;
        let y2 = G * y1 + S2;
        let y3 = G * y2 + S3;
        const invH = this.invH;
        const gHOverD = g * this.hOverD;
        const invFbH = this.invFbH;
        const fbHOverD = this.fbHOverD;

        for (let iter = 0; ; iter++) {
            const ufb = y4 * invFbH;
            const invFb = 1 / Math.sqrt(1 + ufb * ufb);
            const fb = fbHOverD * ufb * invFb;
            const dfb = invFb * invFb * invFb;

            const u1 = (x - k * fb - y1) * invH;
            const u2 = (y1 - y2) * invH;
            const u3 = (y2 - y3) * invH;
            const u4 = (y3 - y4) * invH;

            const iv1 = 1 / Math.sqrt(1 + u1 * u1);
            const iv2 = 1 / Math.sqrt(1 + u2 * u2);
            const iv3 = 1 / Math.sqrt(1 + u3 * u3);
            const iv4 = 1 / Math.sqrt(1 + u4 * u4);

            const r1 = y1 - s1 - gHOverD * u1 * iv1;
            const r2 = y2 - s2 - gHOverD * u2 * iv2;
            const r3 = y3 - s3 - gHOverD * u3 * iv3;
            const r4 = y4 - s4 - gHOverD * u4 * iv4;

            const inv1 = 1 / (1 + g * iv1 * iv1 * iv1);
            const inv2 = 1 / (1 + g * iv2 * iv2 * iv2);
            const inv3 = 1 / (1 + g * iv3 * iv3 * iv3);
            const inv4 = 1 / (1 + g * iv4 * iv4 * iv4);

            const a1 = g * iv1 * iv1 * iv1 * inv1;
            const a2 = g * iv2 * iv2 * iv2 * inv2;
            const a3 = g * iv3 * iv3 * iv3 * inv3;
            const a4 = g * iv4 * iv4 * iv4 * inv4;

            const alpha1 = -k * dfb * a1;
            const beta1 = -r1 * inv1;
            const alpha2 = a2 * alpha1;
            const beta2 = a2 * beta1 - r2 * inv2;
            const alpha3 = a3 * alpha2;
            const beta3 = a3 * beta2 - r3 * inv3;
            const dy4 = (a4 * beta3 - r4 * inv4) / (1 - a4 * alpha3);
            const dy1 = alpha1 * dy4 + beta1;
            const dy2 = alpha2 * dy4 + beta2;
            const dy3 = alpha3 * dy4 + beta3;

            y1 += dy1;
            y2 += dy2;
            y3 += dy3;
            y4 += dy4;
            if (iter === 1 || drive * (Math.abs(dy1) + Math.abs(dy2) + Math.abs(dy3) + Math.abs(dy4)) <= NEWTON_TOLERANCE) break;
        }
        this.s1 = 2 * y1 - s1;
        this.s2 = 2 * y2 - s2;
        this.s3 = 2 * y3 - s3;
        this.s4 = 2 * y4 - s4;
        this.y1 = y1;
        this.y2 = y2;
        this.y3 = y3;
        this.y4 = y4;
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
        const mode = this.mode;
        const hist = this.inHistory;
        const down0 = this.downHistory[0], down1 = this.downHistory[1];
        const down2 = this.downHistory[2], down3 = this.downHistory[3];
        const mask = this.activeMask;
        const m0 = (mask & 1) !== 0;
        const m1 = (mask & 2) !== 0 && out1 !== undefined;
        const m2 = (mask & 4) !== 0 && out2 !== undefined;
        const m3 = (mask & 8) !== 0 && out3 !== undefined;
        const tapScale1 = this.tapScale1, tapScale2 = this.tapScale2, tapScale3 = this.tapScale3;
        let inPos = this.inPos;
        let historyPos = this.historyPos;

        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        this.updateDrive(drive[0]);

        for (let i = 0; i < n; i++) {
            if (i > 0) {
                if (coefficientsMove) this.updateCoefficients(frequency[i * fStep], detune[i * dStep], resonance[i * rStep]);
                if (driveStep) this.updateDrive(drive[i]);
            }
            inPos = inPos === UP_TAPS - 1 ? 0 : inPos + 1;
            hist[inPos] = hist[inPos + UP_TAPS] = input ? input[i] : 0;
            const j = inPos + UP_TAPS;

            for (let p = 0; p < OVERSAMPLE; p++) {
                const x = p === 0 ? upsample(UP0, hist, j)
                    : p === 1 ? upsample(UP1, hist, j)
                    : p === 2 ? upsample(UP2, hist, j)
                    : upsample(UP3, hist, j);
                if (mode === DIODE) this.tickDiode(x);
                else if (mode === OTA) this.tickOta(x);
                else this.tickTransistor(x);
                if (m0) down0[historyPos] = down0[historyPos + FIR_TAPS] = this.y4;
                if (m1) down1[historyPos] = down1[historyPos + FIR_TAPS] = this.y1 * tapScale1;
                if (m2) down2[historyPos] = down2[historyPos + FIR_TAPS] = this.y2 * tapScale2;
                if (m3) down3[historyPos] = down3[historyPos + FIR_TAPS] = this.y3 * tapScale3;
                historyPos = historyPos === FIR_TAPS - 1 ? 0 : historyPos + 1;
            }

            if (m0) out0[i] = decimate(down0, historyPos);
            if (m1) out1[i] = decimate(down1, historyPos);
            if (m2) out2[i] = decimate(down2, historyPos);
            if (m3) out3[i] = decimate(down3, historyPos);
        }

        this.inPos = inPos;
        this.historyPos = historyPos;
        this.flush();
        return true;
    }

    flush() {
        if (Math.abs(this.s1) < FLUSH) this.s1 = 0;
        if (Math.abs(this.s2) < FLUSH) this.s2 = 0;
        if (Math.abs(this.s3) < FLUSH) this.s3 = 0;
        if (Math.abs(this.s4) < FLUSH) this.s4 = 0;
        if (Math.abs(this.y1) < FLUSH) this.y1 = 0;
        if (Math.abs(this.y2) < FLUSH) this.y2 = 0;
        if (Math.abs(this.y3) < FLUSH) this.y3 = 0;
        if (Math.abs(this.y4) < FLUSH) this.y4 = 0;
        if (Math.abs(this.hpS) < FLUSH) this.hpS = 0;
    }
}

registerProcessor("ladder-processor", LadderProcessor);
