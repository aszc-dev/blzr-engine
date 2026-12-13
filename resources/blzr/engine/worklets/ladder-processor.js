// Four-pole ladder lowpass after the TeeBeeFilter of Open303.
// Open303: Copyright (c) 2009 Robin Schmidt (www.rs-met.com), MIT license.
//
// "diode" is Open303's TB_303 mode (coupled stages, coefficient fits for the
// TB-303); "transistor" is its uncoupled LP_24 ladder. Both run at 4x the
// context rate, as in Open303, whose coefficient fits assume that headroom.
// Open303 keeps both modes linear; here the summing point saturates, so the
// resonance peak compresses as the input gets louder.

const OVERSAMPLE = 4;
const FIR_TAPS = 64;
const HEADROOM = 2;
const SELF_OSCILLATION_MARGIN = 1.03;
const FEEDBACK_HIGHPASS_HZ = { diode: 150, transistor: 0 };
// DC gain of the 6, 12 and 18 dB taps: the coupled diode stages settle at 4, 3
// and 2 times the last one.
const TAP_DC_GAIN = { diode: [4, 3, 2], transistor: [1, 1, 1] };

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

function saturate(x) {
    if (x > 3) return 1;
    if (x < -3) return -1;
    const x2 = x * x;
    return x * (27 + x2) / (27 + 9 * x2);
}

function skewResonance(raw) {
    return (1 - Math.exp(-3 * raw)) / (1 - Math.exp(-3));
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
            { name: "drive", defaultValue: 1, minValue: 0.01, maxValue: 20, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.mode = "diode";
        this.osRate = sampleRate * OVERSAMPLE;
        this.inHistory = new Float64Array(FIR_TAPS / OVERSAMPLE);
        this.inPos = 0;
        this.downHistory = [0, 1, 2, 3].map(() => new Float64Array(FIR_TAPS));
        this.historyPos = 0;
        this.y = new Float64Array(5);
        this.b0 = 0;
        this.a1 = 0;
        this.k = 0;
        this.gain = 1;
        this.hpX = 0;
        this.hpY = 0;
        this.setMode((options && options.processorOptions && options.processorOptions.mode) || "diode");
        this.port.onmessage = (e) => {
            if (e.data && e.data.mode) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        if (!(mode in FEEDBACK_HIGHPASS_HZ)) return;
        this.mode = mode;
        this.tapScale = TAP_DC_GAIN[mode].map((g) => 1 / g);
        const fc = FEEDBACK_HIGHPASS_HZ[mode];
        this.hpCoef = fc > 0 ? Math.exp(-2 * Math.PI * fc / this.osRate) : 1;
    }

    updateCoefficients(frequency, detune, resonance) {
        const nyquistGuard = Math.min(20000, 0.45 * sampleRate);
        const cutoff = Math.min(nyquistGuard, Math.max(10, frequency * Math.pow(2, detune / 1200)));
        const wc = 2 * Math.PI * cutoff / this.osRate;
        const raw = Math.min(1, Math.max(0, resonance));
        if (this.mode === "diode") {
            const r = skewResonance(raw);
            const fx = wc * Math.SQRT1_2 / (2 * Math.PI);
            const b0 = (0.00045522346 + 6.1922189 * fx) / (1 + 12.358354 * fx + 4.4156345 * fx * fx);
            const k = fx * (fx * (fx * (fx * (fx * (fx + 7198.6997) - 5837.7917) - 476.47308) + 614.95611) + 213.87126) + 16.998792;
            this.b0 = b0;
            this.k = k * r;
            this.gain = ((k / 17 - 1) * r + 1) * (1 + r);
        } else {
            this.a1 = stageCoefficient(wc);
            this.k = raw * SELF_OSCILLATION_MARGIN * feedbackScale(wc);
            this.gain = 1;
        }
    }

    tick(x, drive) {
        const y = this.y;
        const fb = this.k * y[4];
        let hp = fb;
        if (this.hpCoef < 1) {
            hp = this.hpCoef * (this.hpY + fb - this.hpX);
            this.hpX = fb;
            this.hpY = hp;
        }
        const y0 = HEADROOM * saturate(drive * (x - hp) / HEADROOM) / drive;
        if (this.mode === "diode") {
            const b0 = this.b0;
            y[1] += 2 * b0 * (y0 - y[1] + y[2]);
            y[2] += b0 * (y[1] - 2 * y[2] + y[3]);
            y[3] += b0 * (y[2] - 2 * y[3] + y[4]);
            y[4] += b0 * (y[3] - 2 * y[4]);
        } else {
            const a1 = this.a1;
            y[1] = y0 + a1 * (y0 - y[1]);
            y[2] = y[1] + a1 * (y[1] - y[2]);
            y[3] = y[2] + a1 * (y[2] - y[3]);
            y[4] = y[3] + a1 * (y[3] - y[4]);
        }
    }

    process(inputs, outputs, parameters) {
        const input = inputs[0] && inputs[0][0];
        const outs = outputs.map((o) => o[0]);
        const n = outs[0].length;
        const { frequency, detune, resonance, drive } = parameters;
        const aRate = frequency.length > 1 || detune.length > 1 || resonance.length > 1;
        this.updateCoefficients(frequency[0], detune[0], resonance[0]);
        const hist = this.inHistory;
        const phaseLen = hist.length;
        const down = this.downHistory;
        const y = this.y;

        for (let i = 0; i < n; i++) {
            if (aRate && i > 0) {
                this.updateCoefficients(
                    frequency[frequency.length > 1 ? i : 0],
                    detune[detune.length > 1 ? i : 0],
                    resonance[resonance.length > 1 ? i : 0]);
            }
            const d = drive[drive.length > 1 ? i : 0];
            const scale = this.gain;
            this.inPos = this.inPos === phaseLen - 1 ? 0 : this.inPos + 1;
            hist[this.inPos] = input ? input[i] * OVERSAMPLE : 0;

            for (let p = 0; p < OVERSAMPLE; p++) {
                let xs = 0;
                for (let m = 0, j = this.inPos; m < phaseLen; m++) {
                    xs += FIR[p + m * OVERSAMPLE] * hist[j];
                    j = j === 0 ? phaseLen - 1 : j - 1;
                }
                this.tick(xs, d);
                const pos = this.historyPos;
                down[0][pos] = y[4] * scale;
                down[1][pos] = y[1] * scale * this.tapScale[0];
                down[2][pos] = y[2] * scale * this.tapScale[1];
                down[3][pos] = y[3] * scale * this.tapScale[2];
                this.historyPos = pos === FIR_TAPS - 1 ? 0 : pos + 1;
            }

            const last = this.historyPos === 0 ? FIR_TAPS - 1 : this.historyPos - 1;
            for (let o = 0; o < outs.length && o < 4; o++) {
                let s = 0;
                const h = down[o];
                for (let t = 0, j = last; t < FIR_TAPS; t++) {
                    s += FIR[t] * h[j];
                    j = j === 0 ? FIR_TAPS - 1 : j - 1;
                }
                outs[o][i] = s;
            }
        }
        return true;
    }
}

registerProcessor("ladder-processor", LadderProcessor);
