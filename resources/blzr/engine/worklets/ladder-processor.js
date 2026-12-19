// Four-pole ladder lowpass: Stinchcombe TB-303 diode ladder (ZDF/TPT) and
// uncoupled Moog transistor ladder (LP_24). Both run at 4x the context rate
// with an odd saturator at the summing point so the resonance peak compresses
// as input level rises.
//
// "diode": T. Stinchcombe's coupled diode ladder (C1 = C/2, denominator
// 0.5 s^4 + 4 s^3 + 10 s^2 + 8 s + 1, oscillation threshold k = 17 at
// w = sqrt(2) w0), discretised via trapezoidal integration (ZDF/TPT) with a
// 10 Hz coupling-capacitor highpass in the feedback path, uncompensated.
// "transistor": uncoupled 4-pole ladder after Open303 LP_24 (MIT, Robin Schmidt).

const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const HEADROOM = 2;
const OTA_FB_HEADROOM = 0.5;
const SELF_OSCILLATION_MARGIN = 1.03;
// Transistor resonance raises the peak over the passband evenly, TAPER_DB per
// unit, up to TAPER_END; above it the feedback crosses the oscillation
// threshold and reaches SELF_OSCILLATION_MARGIN at full resonance.
const TAPER_DB = 50;
const TAPER_END = 0.97;
const DIODE_MAX_K = 16.5;
// The IR3109 runs out of control current near 36 kHz, well above the audio
// band, so an open ota filter loses less treble than the other two.
const OTA_MAX_CUTOFF_HZ = 36000;
const FEEDBACK_HIGHPASS_HZ = { diode: 10, transistor: 0, ota: 0 };
const TAP_DC_GAIN = { diode: [4, 3, 2], transistor: [1, 1, 1], ota: [1, 1, 1] };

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

// Both histories hold every sample twice, one window length apart, so a window
// never wraps. The filter is symmetric: samples equally far from its centre
// share a tap.
function decimate(history, start) {
    let sum = 0;
    for (let i = 0, j = start, k = start + FIR_TAPS - 1; i < FIR_TAPS / 2; i++, j++, k--) {
        sum += FIR[i] * (history[j] + history[k]);
    }
    return sum;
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
        this.mode = "diode";
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.osRate = sampleRate * OVERSAMPLE;
        this.inHistory = new Float64Array(2 * FIR_TAPS / OVERSAMPLE);
        this.inPos = 0;
        this.downHistory = [0, 1, 2, 3].map(() => new Float64Array(2 * FIR_TAPS));
        this.historyPos = 0;
        this.y = new Float64Array(5);
        this.s = new Float64Array(5);
        this.g = 0;
        this.invD1 = 0;
        this.invD2 = 0;
        this.invD3 = 0;
        this.invD4 = 0;
        this.da1 = 0;
        this.da2 = 0;
        this.da3 = 0;
        this.da4 = 0;
        this.G4 = 0;
        this.otaG = 0;
        this.otaInv1pG = 1;
        this.otaG4 = 0;
        this.hpG = 0;
        this.hpGain = 1;
        this.hpS = 0;
        this.a1 = 0;
        this.k = 0;
        this.activeMask = 15;
        this.setMode((options && options.processorOptions && options.processorOptions.mode) || "diode");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (!e.data) return;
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

    setMode(mode) {
        if (!(mode in FEEDBACK_HIGHPASS_HZ)) return;
        this.mode = mode;
        this.lastFrequency = NaN;
        this.tapScale = TAP_DC_GAIN[mode].map((g) => 1 / g);
        const fc = FEEDBACK_HIGHPASS_HZ[mode];
        this.hpG = fc > 0 ? Math.tan(Math.PI * fc / this.osRate) : 0;
        this.hpGain = 1 / (1 + this.hpG);
        this.s.fill(0);
        this.hpS = 0;
    }

    updateCoefficients(frequency, detune, resonance) {
        if (frequency === this.lastFrequency && detune === this.lastDetune
            && resonance === this.lastResonance) return;
        this.lastFrequency = frequency;
        this.lastDetune = detune;
        this.lastResonance = resonance;
        const ceiling = this.mode === "ota" ? OTA_MAX_CUTOFF_HZ : Math.min(20000, 0.45 * sampleRate);
        const cutoff = Math.min(ceiling, Math.max(10, frequency * Math.pow(2, detune / 1200)));
        const raw = Math.min(1, Math.max(0, resonance));
        if (this.mode === "diode") {
            const g = Math.tan(Math.PI * cutoff / this.osRate) * Math.SQRT1_2;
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
            this.k = DIODE_MAX_K * skewResonance(raw);
        } else if (this.mode === "ota") {
            const g = Math.tan(Math.PI * cutoff / this.osRate);
            const inv1pG = 1 / (1 + g);
            const G = g * inv1pG;
            this.g = g;
            this.otaG = G;
            this.otaInv1pG = inv1pG;
            this.otaG4 = G * G * G * G;
            this.k = 4 * transistorFeedback(raw);
        } else {
            const wc = 2 * Math.PI * cutoff / this.osRate;
            this.a1 = stageCoefficient(wc);
            this.k = transistorFeedback(raw) * feedbackScale(wc);
        }
    }

    tick(x, drive) {
        const y = this.y;
        if (this.mode === "diode") {
            const s = this.s;
            const g = this.g;
            const b4 = s[4] * this.invD4;
            const b3 = (s[3] + g * b4) * this.invD3;
            const b2 = (s[2] + g * b3) * this.invD2;
            const b1 = (s[1] + 2 * g * b2) * this.invD1;
            const S4 = b4 + this.da4 * (b3 + this.da3 * (b2 + this.da2 * b1));
            const kHp = this.k * this.hpGain;
            const uLin = x - kHp * (S4 - this.hpS);
            const K = kHp * this.G4;
            const invH = drive / HEADROOM;
            const hOverD = HEADROOM / drive;
            let u = uLin / (1 + K);
            let su = u * invH;
            u -= (u + K * hOverD * saturate(su) - uLin) / (1 + K * dSaturate(su));
            su = u * invH;
            u -= (u + K * hOverD * saturate(su) - uLin) / (1 + K * dSaturate(su));
            const y0 = hOverD * saturate(u * invH);
            const y1 = this.da1 * y0 + b1;
            const y2 = this.da2 * y1 + b2;
            const y3 = this.da3 * y2 + b3;
            const y4 = this.da4 * y3 + b4;
            const hp = this.hpGain * (y4 - this.hpS);
            s[1] = 2 * y1 - s[1];
            s[2] = 2 * y2 - s[2];
            s[3] = 2 * y3 - s[3];
            s[4] = 2 * y4 - s[4];
            this.hpS += 2 * this.hpG * hp;
            y[1] = y1;
            y[2] = y2;
            y[3] = y3;
            y[4] = y4;
        } else if (this.mode === "ota") {
            const s = this.s;
            const g = this.g;
            const G = this.otaG;
            const inv1pG = this.otaInv1pG;
            const k = this.k;
            const S1 = s[1] * inv1pG;
            const S2 = s[2] * inv1pG;
            const S3 = s[3] * inv1pG;
            const S4 = s[4] * inv1pG;
            const S = G * (G * (G * S1 + S2) + S3) + S4;
            let y4 = (this.otaG4 * x + S) / (1 + k * this.otaG4);
            let y1 = G * (x - k * y4) + S1;
            let y2 = G * y1 + S2;
            let y3 = G * y2 + S3;
            const invH = drive / HEADROOM;
            const hOverD = HEADROOM / drive;
            const invFbH = drive / OTA_FB_HEADROOM;
            const fbHOverD = OTA_FB_HEADROOM / drive;
            for (let iter = 0; iter < 2; iter++) {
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

                const r1 = y1 - s[1] - g * hOverD * u1 * iv1;
                const r2 = y2 - s[2] - g * hOverD * u2 * iv2;
                const r3 = y3 - s[3] - g * hOverD * u3 * iv3;
                const r4 = y4 - s[4] - g * hOverD * u4 * iv4;

                const g1 = g * iv1 * iv1 * iv1;
                const g2 = g * iv2 * iv2 * iv2;
                const g3 = g * iv3 * iv3 * iv3;
                const g4 = g * iv4 * iv4 * iv4;

                const inv1 = 1 / (1 + g1);
                const inv2 = 1 / (1 + g2);
                const inv3 = 1 / (1 + g3);
                const inv4 = 1 / (1 + g4);

                const a1 = g1 * inv1;
                const a2 = g2 * inv2;
                const a3 = g3 * inv3;
                const a4 = g4 * inv4;

                const alpha1 = -k * dfb * a1;
                const beta1 = -r1 * inv1;
                const alpha2 = a2 * alpha1;
                const beta2 = a2 * beta1 - r2 * inv2;
                const alpha3 = a3 * alpha2;
                const beta3 = a3 * beta2 - r3 * inv3;
                const dy4 = (a4 * beta3 - r4 * inv4) / (1 - a4 * alpha3);

                y1 += alpha1 * dy4 + beta1;
                y2 += alpha2 * dy4 + beta2;
                y3 += alpha3 * dy4 + beta3;
                y4 += dy4;
            }
            s[1] = 2 * y1 - s[1];
            s[2] = 2 * y2 - s[2];
            s[3] = 2 * y3 - s[3];
            s[4] = 2 * y4 - s[4];
            y[1] = y1;
            y[2] = y2;
            y[3] = y3;
            y[4] = y4;
        } else {
            const y0 = HEADROOM * saturate(drive * (x - this.k * y[4]) / HEADROOM) / drive;
            const a1 = this.a1;
            y[1] = y0 + a1 * (y0 - y[1]);
            y[2] = y[1] + a1 * (y[1] - y[2]);
            y[3] = y[2] + a1 * (y[2] - y[3]);
            y[4] = y[3] + a1 * (y[3] - y[4]);
        }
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
        const y = this.y;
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
                if (m0) down[0][pos] = down[0][pos + FIR_TAPS] = y[4];
                if (m1) down[1][pos] = down[1][pos + FIR_TAPS] = y[1] * this.tapScale[0];
                if (m2) down[2][pos] = down[2][pos + FIR_TAPS] = y[2] * this.tapScale[1];
                if (m3) down[3][pos] = down[3][pos + FIR_TAPS] = y[3] * this.tapScale[2];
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

registerProcessor("ladder-processor", LadderProcessor);
