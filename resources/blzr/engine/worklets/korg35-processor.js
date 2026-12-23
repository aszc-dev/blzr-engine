/**
 * Korg35 (MS-20) two-pole Sallen-Key filter, lowpass or highpass, ZDF/TPT at
 * 4x the context rate behind a 64-tap Blackman windowed-sinc FIR (polyphase on
 * the way up, symmetric on the way down). The feedback path clips with a diode
 * sigmoid (headroom 0.5) and the integrators saturate (headroom 2); there is
 * no passband loss as resonance rises. Drive works as sat(drive * x) / drive,
 * so it changes the distortion, not the small-signal level.
 *
 * The implicit step is solved by Newton iteration started from the linear
 * solution; the second iteration runs only while the first still moved the
 * output by more than 1e-4 in drive-scaled units. The feedback term is carried
 * over from the last iteration with its first-order correction, so no extra
 * square root is spent after the solve.
 *
 * Input 0: signal. Output 0: filtered signal.
 * Parameters (a-rate): frequency (Hz), detune (cents), resonance (0..1),
 * drive (0.5..20).
 * Options: processorOptions.mode, "lowpass" (default) or "highpass".
 * Messages: { stop: true } ends the processor; { mode } switches the response
 * and clears the state.
 */
const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const UP_TAPS = FIR_TAPS / OVERSAMPLE;
const HEADROOM = 2;
const FB_HEADROOM = 0.5;
const TAPER_DB = 40;
const TAPER_END = 0.97;
const SELF_OSC_K = 2.06;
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

function kFromResonance(raw) {
    if (raw <= TAPER_END) return 2 * (1 - Math.pow(10, -TAPER_DB * raw / 20));
    const atEnd = 2 * (1 - Math.pow(10, -TAPER_DB * TAPER_END / 20));
    return atEnd + (SELF_OSC_K - atEnd) * (raw - TAPER_END) / (1 - TAPER_END);
}

class Korg35Processor extends AudioWorkletProcessor {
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
        this.highpass = false;
        this.nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        this.piOverOsRate = Math.PI / (sampleRate * OVERSAMPLE);
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.lastCutoff = NaN;
        this.lastDrive = NaN;
        this.detuneRatio = 1;
        this.inHistory = new Float64Array(2 * UP_TAPS);
        this.inPos = 0;
        this.downHistory = new Float64Array(2 * FIR_TAPS);
        this.historyPos = 0;
        this.s1 = 0;
        this.s2 = 0;
        this.s3 = 0;
        this.G = 0;
        this.inv1pG = 1;
        this.k = 0;
        this.invLinDenom = 1;
        this.drive = 1;
        this.invH = 1 / HEADROOM;
        this.hOverD = HEADROOM;
        this.invFbH = 1 / FB_HEADROOM;
        this.fbHOverD = FB_HEADROOM;
        this.setMode(options?.processorOptions?.mode || "lowpass");
        this.port.onmessage = (e) => {
            if (!e.data) return;
            if (e.data.stop) { this.stopped = true; return; }
            if (e.data.mode) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        if (mode !== "lowpass" && mode !== "highpass") return;
        this.highpass = mode === "highpass";
        this.s1 = 0;
        this.s2 = 0;
        this.s3 = 0;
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
                const g = tanPade(this.piOverOsRate * cutoff);
                this.inv1pG = 1 / (1 + g);
                this.G = g * this.inv1pG;
                moved = true;
            }
        }
        if (resonance !== this.lastResonance) {
            this.lastResonance = resonance;
            this.k = kFromResonance(Math.min(1, Math.max(0, resonance)));
            moved = true;
        }
        if (moved) this.invLinDenom = 1 / (1 - this.k * this.G * (1 - this.G));
    }

    updateDrive(drive) {
        if (drive === this.lastDrive) return;
        this.lastDrive = drive;
        this.drive = drive;
        this.invH = drive / HEADROOM;
        this.hOverD = HEADROOM / drive;
        this.invFbH = drive / FB_HEADROOM;
        this.fbHOverD = FB_HEADROOM / drive;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const output = outputs[0]?.[0];
        if (!output) return true;
        const n = output.length;
        const { frequency, detune, resonance, drive } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const rStep = resonance.length > 1 ? 1 : 0;
        const driveStep = drive.length > 1 ? 1 : 0;
        const coefficientsMove = (fStep | dStep | rStep) !== 0;
        const highpass = this.highpass;
        const hist = this.inHistory;
        const down = this.downHistory;
        let inPos = this.inPos;
        let historyPos = this.historyPos;
        let s1 = this.s1;
        let s2 = this.s2;
        let s3 = this.s3;

        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        this.updateDrive(drive[0]);

        for (let i = 0; i < n; i++) {
            if (i > 0) {
                if (coefficientsMove) this.updateCoefficients(frequency[i * fStep], detune[i * dStep], resonance[i * rStep]);
                if (driveStep) this.updateDrive(drive[i]);
            }
            const G = this.G;
            const oneMinusG = 1 - G;
            const inv1pG = this.inv1pG;
            const k = this.k;
            const invLinDenom = this.invLinDenom;
            const drv = this.drive;
            const invH = this.invH;
            const hOverD = this.hOverD;
            const invFbH = this.invFbH;
            const kFbHOverD = k * this.fbHOverD;
            const gHOverD = G * hOverD;

            inPos = inPos === UP_TAPS - 1 ? 0 : inPos + 1;
            hist[inPos] = hist[inPos + UP_TAPS] = input ? input[i] : 0;
            const j = inPos + UP_TAPS;

            for (let p = 0; p < OVERSAMPLE; p++) {
                const x = p === 0 ? upsample(UP0, hist, j)
                    : p === 1 ? upsample(UP1, hist, j)
                    : p === 2 ? upsample(UP2, hist, j)
                    : upsample(UP3, hist, j);
                const S1 = s1 * inv1pG;
                const S2 = s2 * inv1pG;
                const S3 = s3 * inv1pG;
                let y;

                if (!highpass) {
                    const v1 = G * x + S1;
                    y = (G * (v1 - S3) + S2) * invLinDenom;
                    let fb;
                    for (let iter = 0; ; iter++) {
                        const ufb = y * invFbH;
                        const ivFb = 1 / Math.sqrt(1 + ufb * ufb);
                        fb = kFbHOverD * ufb * ivFb;
                        const dfb = k * ivFb * ivFb * ivFb;
                        const u = v1 + oneMinusG * fb - S3;
                        const uu = u * invH;
                        const ivU = 1 / Math.sqrt(1 + uu * uu);
                        const r = y - S2 - gHOverD * uu * ivU;
                        const dr = 1 - G * ivU * ivU * ivU * oneMinusG * dfb;
                        const dy = -r / dr;
                        y += dy;
                        fb += dfb * dy;
                        if (iter === 1 || drv * Math.abs(dy) <= NEWTON_TOLERANCE) break;
                    }
                    const y3lp = G * fb + S3;
                    s1 = 2 * v1 - s1;
                    s2 = 2 * y - s2;
                    s3 = 2 * y3lp - s3;
                } else {
                    const y1lp = G * x + S1;
                    const v1 = x - y1lp;
                    y = (oneMinusG * (v1 + S3) - S2) * invLinDenom;
                    let fb;
                    for (let iter = 0; ; iter++) {
                        const ufb = y * invFbH;
                        const ivFb = 1 / Math.sqrt(1 + ufb * ufb);
                        fb = kFbHOverD * ufb * ivFb;
                        const dfb = k * ivFb * ivFb * ivFb;
                        const r = y + S2 - oneMinusG * (v1 + S3 + G * fb);
                        const dr = 1 - oneMinusG * G * dfb;
                        const dy = -r / dr;
                        y += dy;
                        fb += dfb * dy;
                        if (iter === 1 || drv * Math.abs(dy) <= NEWTON_TOLERANCE) break;
                    }
                    const y3lp = G * fb + S3;
                    const y2lp = G * (v1 + y3lp) + S2;
                    s1 = 2 * y1lp - s1;
                    s2 = 2 * y2lp - s2;
                    s3 = 2 * y3lp - s3;
                }

                down[historyPos] = down[historyPos + FIR_TAPS] = y;
                historyPos = historyPos === FIR_TAPS - 1 ? 0 : historyPos + 1;
            }

            output[i] = decimate(down, historyPos);
        }

        this.inPos = inPos;
        this.historyPos = historyPos;
        this.s1 = Math.abs(s1) < FLUSH ? 0 : s1;
        this.s2 = Math.abs(s2) < FLUSH ? 0 : s2;
        this.s3 = Math.abs(s3) < FLUSH ? 0 : s3;
        return true;
    }
}

registerProcessor("korg35-processor", Korg35Processor);
