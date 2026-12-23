/**
 * Band-limited VCO: saw, pulse, triangle, sine and PWM saw from one phase,
 * each on its own output (0..4).
 *
 * Steps are corrected with the two-point polyBLEP (Valimaki and Huovilainen
 * 2007) and slope corners with the two-point polyBLAMP (Esqueda, Valimaki and
 * Bilbao, DAFx 2016), which costs one sample of latency.
 *
 * Inputs: 0 is linear FM, f * (1 + index * fm), and goes through zero so the
 * phase runs backwards; 1 is hard sync, where each rising zero crossing resets
 * the phase at its fractional position.
 * Parameters (a-rate): frequency, detune (cents), pw, index.
 * Messages: { stop: true } ends the processor; { activeOutputs: mask } selects
 * the waves to compute (bit k is output k, default 0b11111). A wave that
 * becomes active starts from its value at the current phase.
 *
 * The pulse is high for the first `pw` of the cycle and swings +-1, so its
 * mean is 2 * pw - 1, as on a DC-coupled analog VCO. The PWM saw is the saw
 * gated by `pw`.
 */

const SAW = 0, PULSE = 1, TRI = 2, SINE = 3, PWM_SAW = 4, WAVES = 5;
const ALL_WAVES = 0b11111;
const ZERO_EDGE_WAVES = (1 << SAW) | (1 << PULSE) | (1 << PWM_SAW);
const PW_EDGE_WAVES = (1 << PULSE) | (1 << PWM_SAW);
const TRI_EDGE_WAVES = 1 << TRI;
const TWO_PI = 2 * Math.PI;
const CENTS_TO_NEPER = Math.LN2 / 1200;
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

function passedForward(edge, a, b, tauEnd, dt) {
    if (edge > a && edge <= b) return tauEnd + (b - edge) / dt;
    const next = edge + 1;
    if (next > a && next <= b) return tauEnd + (b - next) / dt;
    return -1;
}

function passedAny(edge, a, b, tauEnd, dt) {
    const lo = Math.min(a, b), hi = Math.max(a, b);
    for (let k = Math.floor(lo - edge); k <= Math.ceil(hi - edge); k++) {
        const e = edge + k;
        if (b > a ? e > a && e <= b : e <= a && e > b) {
            return tauEnd + (b - e) / dt;
        }
    }
    return -1;
}

class VcoProcessor extends AudioWorkletProcessor {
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
        this.activeMask = ALL_WAVES;
        this.phase = 0;
        this.lastSync = 0;
        this.lastDetune = 0;
        this.detuneRatio = 1;
        this.lastPw = 0.5;
        this.dirty = false;
        this.pending = new Float64Array(WAVES);
        this.delta = new Float64Array(WAVES);
        this.now = new Float64Array(WAVES);
        this.invSampleRate = 1 / sampleRate;
        this.port.onmessage = (e) => {
            if (!e.data) return;
            if (e.data.stop) { this.stopped = true; return; }
            if (typeof e.data.activeOutputs === "number") this.setActiveOutputs(e.data.activeOutputs & ALL_WAVES);
        };
    }

    setActiveOutputs(next) {
        const added = next & ~this.activeMask;
        for (let w = SAW; w < WAVES; w++) {
            if (added & (1 << w)) this.pending[w] = value(w, this.phase, this.lastPw);
        }
        this.activeMask = next;
    }

    correct(wave, tau, h, s) {
        const t2 = tau * tau, u = 1 - tau, u2 = u * u;
        this.delta[wave] += h * t2 / 2 + s * t2 * tau / 6;
        this.now[wave] += -h * u2 / 2 + s * u2 * u / 6;
        this.dirty = true;
    }

    segment(a, b, tauEnd, dt, pw, mask) {
        if (a === b) return;
        const passed = dt > 0 ? passedForward : passedAny;
        const dir = b > a ? 1 : -1;
        const adt = Math.abs(dt);
        let tau;
        if (mask & ZERO_EDGE_WAVES) {
            tau = passed(0, a, b, tauEnd, dt);
            if (tau >= 0) {
                this.correct(SAW, tau, -2 * dir, 0);
                this.correct(PULSE, tau, 2 * dir, 0);
                this.correct(PWM_SAW, tau, -dir, 2 * adt);
            }
        }
        if (mask & PW_EDGE_WAVES) {
            tau = passed(pw, a, b, tauEnd, dt);
            if (tau >= 0) {
                this.correct(PULSE, tau, -2 * dir, 0);
                this.correct(PWM_SAW, tau, (1 - 2 * pw) * dir, -2 * adt);
            }
        }
        if (mask & TRI_EDGE_WAVES) {
            tau = passed(0.25, a, b, tauEnd, dt);
            if (tau >= 0) this.correct(TRI, tau, 0, -8 * adt);
            tau = passed(0.75, a, b, tauEnd, dt);
            if (tau >= 0) this.correct(TRI, tau, 0, 8 * adt);
        }
    }

    reset(p, tau, dt, pw, mask) {
        for (let w = SAW; w < WAVES; w++) {
            if (!(mask & (1 << w))) continue;
            const h = value(w, 0, pw) - value(w, p, pw);
            const s = (slope(w, 0, pw) - slope(w, p, pw)) * dt;
            if (h !== 0 || s !== 0) this.correct(w, tau, h, s);
        }
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const o0 = outputs[0]?.[0], o1 = outputs[1]?.[0], o2 = outputs[2]?.[0];
        const o3 = outputs[3]?.[0], o4 = outputs[4]?.[0];
        const first = o0 ?? o1 ?? o2 ?? o3 ?? o4;
        if (!first) return true;
        const n = first.length;
        const fm = inputs[0]?.[0];
        const sync = inputs[1]?.[0];
        const { frequency, detune, pw: pws, index } = parameters;
        const fStep = frequency.length > 1 ? 1 : 0;
        const dStep = detune.length > 1 ? 1 : 0;
        const pStep = pws.length > 1 ? 1 : 0;
        const iStep = index.length > 1 ? 1 : 0;
        const mask = this.activeMask & ((o0 ? 1 : 0) | (o1 ? 2 : 0) | (o2 ? 4 : 0) | (o3 ? 8 : 0) | (o4 ? 16 : 0));
        const m0 = mask & 1, m1 = mask & 2, m2 = mask & 4, m3 = mask & 8, m4 = mask & 16;
        const invSampleRate = this.invSampleRate;
        const delta = this.delta, now = this.now;
        const pending = this.pending;
        let p0 = pending[0], p1 = pending[1], p2 = pending[2], p3 = pending[3], p4 = pending[4];
        let phase = this.phase;
        let pw = this.lastPw;

        for (let i = 0; i < n; i++) {
            const cents = detune[i * dStep];
            if (cents !== this.lastDetune) {
                this.lastDetune = cents;
                this.detuneRatio = Math.exp(cents * CENTS_TO_NEPER);
            }
            const f = frequency[i * fStep] * this.detuneRatio * (1 + index[i * iStep] * (fm ? fm[i] : 0));
            const dt = Math.max(-0.5, Math.min(0.5, f * invSampleRate));
            pw = pws[i * pStep];

            const a = phase;
            let next;
            if (sync) {
                const x = sync[i];
                const last = this.lastSync;
                this.lastSync = x;
                if (last <= 0 && x > 0) {
                    const tau = x / (x - last);
                    const before = a + dt * (1 - tau);
                    this.segment(a, before, tau, dt, pw, mask);
                    this.reset(wrap(before), tau, dt, pw, mask);
                    next = dt * tau;
                    this.segment(0, next, 0, dt, pw, mask);
                } else {
                    next = a + dt;
                    this.segment(a, next, 0, dt, pw, mask);
                }
            } else {
                next = a + dt;
                this.segment(a, next, 0, dt, pw, mask);
            }
            phase = wrap(next);

            if (this.dirty) {
                p0 += delta[0]; p1 += delta[1]; p2 += delta[2]; p3 += delta[3]; p4 += delta[4];
            }
            if (m0) { o0[i] = p0; p0 = 2 * phase - 1; }
            if (m1) { o1[i] = p1; p1 = phase < pw ? 1 : -1; }
            if (m2) { o2[i] = p2; p2 = phase < 0.25 ? 4 * phase : phase < 0.75 ? 2 - 4 * phase : 4 * phase - 4; }
            if (m3) { o3[i] = p3; p3 = Math.sin(TWO_PI * phase); }
            if (m4) { o4[i] = p4; p4 = phase < pw ? 2 * phase - 1 : 0; }
            if (this.dirty) {
                p0 += now[0]; p1 += now[1]; p2 += now[2]; p3 += now[3]; p4 += now[4];
                delta.fill(0);
                now.fill(0);
                this.dirty = false;
            }
        }

        pending[0] = p0; pending[1] = p1; pending[2] = p2; pending[3] = p3; pending[4] = p4;
        this.phase = phase;
        this.lastPw = pw;
        return true;
    }
}

registerProcessor("vco-processor", VcoProcessor);
