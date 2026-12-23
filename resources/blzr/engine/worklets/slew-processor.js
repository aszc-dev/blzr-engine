/**
 * Slew limiter: a one-pole lag with separate rise and fall time constants.
 * Unlike the envelope follower it does not rectify, so it smooths bipolar
 * control signals. An unconnected input reads as silence and the output falls
 * to zero. The asymptotic tail is closed once the output is within 1e-9 of
 * the target, so a settled slew stops touching downstream caches.
 *
 * Input 0: signal. Output 0: smoothed signal.
 * Parameters (a-rate, seconds): rise, fall. Time constants are one-pole taus.
 * Messages: { stop: true } ends the processor.
 */
const SETTLED = 1e-9;

class SlewProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "rise", defaultValue: 0.05, minValue: 0.0001, maxValue: 10, automationRate: "a-rate" },
            { name: "fall", defaultValue: 0.05, minValue: 0.0001, maxValue: 10, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
        this.y = 0;
        this.lastRise = NaN;
        this.riseCoef = 0;
        this.lastFall = NaN;
        this.fallCoef = 0;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const out = outputs[0]?.[0];
        if (!out) return true;
        const rise = parameters.rise;
        const fall = parameters.fall;
        const riseStep = rise.length > 1 ? 1 : 0;
        const fallStep = fall.length > 1 ? 1 : 0;
        const minusInvRate = -1 / sampleRate;
        let y = this.y;

        for (let i = 0; i < out.length; i++) {
            const target = input ? input[i] : 0;
            let coef;
            if (target > y) {
                const tau = rise[i * riseStep];
                if (tau !== this.lastRise) {
                    this.lastRise = tau;
                    this.riseCoef = Math.exp(minusInvRate / tau);
                }
                coef = this.riseCoef;
            } else {
                const tau = fall[i * fallStep];
                if (tau !== this.lastFall) {
                    this.lastFall = tau;
                    this.fallCoef = Math.exp(minusInvRate / tau);
                }
                coef = this.fallCoef;
            }
            y = target + coef * (y - target);
            if (Math.abs(y - target) < SETTLED) y = target;
            out[i] = y;
        }

        if (Math.abs(y) < 1e-30) y = 0;
        this.y = y;
        return true;
    }
}

registerProcessor("slew-processor", SlewProcessor);
