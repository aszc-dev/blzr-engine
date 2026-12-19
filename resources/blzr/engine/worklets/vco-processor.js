// Band-limited VCO: saw, pulse, triangle and sine from one phase, each on its
// own output. Steps are corrected with the two-point polyBLEP (Välimäki and
// Huovilainen 2007) and slope corners with the two-point polyBLAMP (Esqueda,
// Välimäki and Bilbao, DAFx 2016), which costs one sample of latency.
//
// Input 0 is linear FM: the frequency is f·(1 + index·fm), and it goes
// through zero, so the phase runs backwards. Input 1 is hard sync: each rising
// zero crossing resets the phase, at its fractional position.
//
// The pulse is high for the first `pw` of the cycle and swings ±1, so its mean
// is 2·pw − 1, as on a DC-coupled analog VCO.

const SAW = 0, PULSE = 1, TRI = 2, SINE = 3, PWM_SAW = 4, WAVES = 5;
const TWO_PI = 2 * Math.PI;

// A phase just below zero must stay below one: rounding it to exactly 1 would
// pass the edge at zero a second time.
const BELOW_ONE = 1 - Number.EPSILON / 2;

function wrap(p) {
    return Math.min(p - Math.floor(p), BELOW_ONE);
}

function value(wave, p, pw) {
    switch (wave) {
    case SAW: return 2 * p - 1;
    case PULSE: return p < pw ? 1 : -1;
    case TRI: return p < 0.25 ? 4 * p : p < 0.75 ? 2 - 4 * p : 4 * p - 4;
    case PWM_SAW: return p < pw ? 2 * p - 1 : 0;
    default: return Math.sin(TWO_PI * p);
    }
}

function slope(wave, p, pw) {
    switch (wave) {
    case SAW: return 2;
    case PULSE: return 0;
    case TRI: return p < 0.25 || p >= 0.75 ? 4 : -4;
    case PWM_SAW: return p < pw ? 2 : 0;
    default: return TWO_PI * Math.cos(TWO_PI * p);
    }
}

class Vco extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "frequency", defaultValue: 220, minValue: 0, maxValue: 20000, automationRate: "a-rate" },
            { name: "detune", defaultValue: 0, minValue: -4800, maxValue: 4800, automationRate: "a-rate" },
            { name: "pw", defaultValue: 0.5, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "index", defaultValue: 0, minValue: 0, maxValue: 10, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
        this.phase = 0;
        this.lastSync = 0;
        this.lastDetune = 0;
        this.detuneRatio = 1;
        this.pending = new Float64Array(WAVES);
        this.now = new Float64Array(WAVES);
    }

    // A step of height h and a slope change of s (per sample) that happened
    // tau samples before the current sample.
    correct(wave, tau, h, s) {
        const t2 = tau * tau, u = 1 - tau, u2 = u * u;
        this.pending[wave] += h * t2 / 2 + s * t2 * tau / 6;
        this.now[wave] += -h * u2 / 2 + s * u2 * u / 6;
    }

    // When the phase, moving from a to b (unwrapped, |b − a| ≤ 0.5), passes
    // `edge`: samples before the current one, where b is reached tauEnd
    // samples before it; −1 when it does not pass. An edge holds the value on
    // its right, so leaving it backwards passes it and landing on it does not.
    static passed(edge, a, b, tauEnd, dt) {
        const lo = Math.min(a, b), hi = Math.max(a, b);
        for (let k = Math.floor(lo - edge); k <= Math.ceil(hi - edge); k++) {
            const e = edge + k;
            if (b > a ? e > a && e <= b : e <= a && e > b) {
                return tauEnd + (b - e) / dt;
            }
        }
        return -1;
    }

    segment(a, b, tauEnd, dt, pw) {
        if (a === b) return;
        const dir = b > a ? 1 : -1;
        const adt = Math.abs(dt);
        let tau = Vco.passed(0, a, b, tauEnd, dt);
        if (tau >= 0) {
            this.correct(SAW, tau, -2 * dir, 0);
            this.correct(PULSE, tau, 2 * dir, 0);
            this.correct(PWM_SAW, tau, -dir, 2 * adt);
        }
        tau = Vco.passed(pw, a, b, tauEnd, dt);
        if (tau >= 0) {
            this.correct(PULSE, tau, -2 * dir, 0);
            this.correct(PWM_SAW, tau, (1 - 2 * pw) * dir, -2 * adt);
        }
        tau = Vco.passed(0.25, a, b, tauEnd, dt);
        if (tau >= 0) this.correct(TRI, tau, 0, -8 * adt);
        tau = Vco.passed(0.75, a, b, tauEnd, dt);
        if (tau >= 0) this.correct(TRI, tau, 0, 8 * adt);
    }

    // Hard sync tau samples before the current sample, from phase p to 0.
    reset(p, tau, dt, pw) {
        for (let w = SAW; w < WAVES; w++) {
            const h = value(w, 0, pw) - value(w, p, pw);
            const s = (slope(w, 0, pw) - slope(w, p, pw)) * dt;
            if (h !== 0 || s !== 0) this.correct(w, tau, h, s);
        }
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const fm = inputs[0] && inputs[0][0];
        const sync = inputs[1] && inputs[1][0];
        const outs = outputs.map((o) => o[0]);
        const { frequency, detune, pw: pws, index } = parameters;
        const pending = this.pending, now = this.now;
        const n = outs[0].length;
        for (let i = 0; i < n; i++) {
            const cents = detune[detune.length > 1 ? i : 0];
            if (cents !== this.lastDetune) {
                this.lastDetune = cents;
                this.detuneRatio = Math.pow(2, cents / 1200);
            }
            const f = frequency[frequency.length > 1 ? i : 0]
                * this.detuneRatio
                * (1 + index[index.length > 1 ? i : 0] * (fm ? fm[i] : 0));
            const dt = Math.max(-0.5, Math.min(0.5, f / sampleRate));
            const pw = pws[pws.length > 1 ? i : 0];
            now.fill(0);

            const a = this.phase;
            const x = sync ? sync[i] : 0;
            const last = this.lastSync;
            const synced = sync && last <= 0 && x > 0;
            this.lastSync = x;
            let p;
            if (synced) {
                const tau = x / (x - last);
                const before = a + dt * (1 - tau);
                this.segment(a, before, tau, dt, pw);
                this.reset(wrap(before), tau, dt, pw);
                p = dt * tau;
                this.segment(0, p, 0, dt, pw);
            } else {
                p = a + dt;
                this.segment(a, p, 0, dt, pw);
            }
            this.phase = wrap(p);

            for (let w = SAW; w < WAVES; w++) {
                if (outs[w]) outs[w][i] = pending[w];
                pending[w] = value(w, this.phase, pw) + now[w];
            }
        }
        return true;
    }
}

registerProcessor("vco-processor", Vco);
