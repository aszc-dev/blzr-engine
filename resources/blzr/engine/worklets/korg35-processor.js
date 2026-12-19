const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const HEADROOM = 2;
const FB_HEADROOM = 0.5;
const TAPER_DB = 40;
const TAPER_END = 0.97;
const SELF_OSC_K = 2.06;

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
        this.mode = "lowpass";
        this.lastFrequency = NaN;
        this.lastDetune = NaN;
        this.lastResonance = NaN;
        this.osRate = sampleRate * OVERSAMPLE;
        this.inHistory = new Float64Array(2 * FIR_TAPS / OVERSAMPLE);
        this.inPos = 0;
        this.downHistory = new Float64Array(2 * FIR_TAPS);
        this.historyPos = 0;
        this.s1 = 0;
        this.s2 = 0;
        this.s3 = 0;
        this.G = 0;
        this.inv1pG = 1;
        this.k = 0;
        this.setMode((options && options.processorOptions && options.processorOptions.mode) || "lowpass");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && e.data.mode) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        if (mode !== "lowpass" && mode !== "highpass") return;
        this.mode = mode;
        this.lastFrequency = NaN;
        this.s1 = 0;
        this.s2 = 0;
        this.s3 = 0;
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
        const g = Math.tan(Math.PI * cutoff / this.osRate);
        this.inv1pG = 1 / (1 + g);
        this.G = g * this.inv1pG;
        this.k = kFromResonance(raw);
    }

    tick(x, drive) {
        const G = this.G;
        const oneMinusG = 1 - G;
        const inv1pG = this.inv1pG;
        const k = this.k;
        const S1 = this.s1 * inv1pG;
        const S2 = this.s2 * inv1pG;
        const S3 = this.s3 * inv1pG;
        const invFbH = drive / FB_HEADROOM;
        const fbHOverD = FB_HEADROOM / drive;
        const linDenom = 1 - k * G * oneMinusG;

        if (this.mode === "lowpass") {
            const invH = drive / HEADROOM;
            const hOverD = HEADROOM / drive;
            const v1 = G * x + S1;
            let y = (G * (v1 - S3) + S2) / linDenom;
            for (let iter = 0; iter < 2; iter++) {
                const ufb = y * invFbH;
                const ivFb = 1 / Math.sqrt(1 + ufb * ufb);
                const fb = k * fbHOverD * ufb * ivFb;
                const dfb = k * ivFb * ivFb * ivFb;
                const u = v1 + oneMinusG * fb - S3;
                const uu = u * invH;
                const ivU = 1 / Math.sqrt(1 + uu * uu);
                const r = y - S2 - G * hOverD * uu * ivU;
                const dr = 1 - G * ivU * ivU * ivU * oneMinusG * dfb;
                y -= r / dr;
            }
            const ufb = y * invFbH;
            const fb = k * fbHOverD * ufb / Math.sqrt(1 + ufb * ufb);
            const y3lp = G * fb + S3;
            this.s1 = 2 * v1 - this.s1;
            this.s2 = 2 * y - this.s2;
            this.s3 = 2 * y3lp - this.s3;
            return y;
        } else {
            const y1lp = G * x + S1;
            const v1 = x - y1lp;
            let y = (oneMinusG * (v1 + S3) - S2) / linDenom;
            for (let iter = 0; iter < 2; iter++) {
                const ufb = y * invFbH;
                const ivFb = 1 / Math.sqrt(1 + ufb * ufb);
                const fb = k * fbHOverD * ufb * ivFb;
                const dfb = k * ivFb * ivFb * ivFb;
                const r = y + S2 - oneMinusG * (v1 + S3 + G * fb);
                const dr = 1 - oneMinusG * G * dfb;
                y -= r / dr;
            }
            const ufb = y * invFbH;
            const fb = k * fbHOverD * ufb / Math.sqrt(1 + ufb * ufb);
            const y3lp = G * fb + S3;
            const u = v1 + y3lp;
            const y2lp = G * u + S2;
            this.s1 = 2 * y1lp - this.s1;
            this.s2 = 2 * y2lp - this.s2;
            this.s3 = 2 * y3lp - this.s3;
            return y;
        }
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0] && inputs[0][0];
        const output = outputs[0][0];
        const n = output.length;
        const { frequency, detune, resonance, drive } = parameters;
        const aRate = frequency.length > 1 || detune.length > 1 || resonance.length > 1;
        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        const hist = this.inHistory;
        const phaseLen = hist.length / 2;
        const down = this.downHistory;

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
                const y = this.tick(xs, d);
                const pos = this.historyPos;
                down[pos] = down[pos + FIR_TAPS] = y;
                this.historyPos = pos === FIR_TAPS - 1 ? 0 : pos + 1;
            }

            output[i] = decimate(down, this.historyPos);
        }
        return true;
    }
}

registerProcessor("korg35-processor", Korg35Processor);
