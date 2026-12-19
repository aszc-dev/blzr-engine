// Slew limiter: a one-pole lag with separate rise and fall time constants.
// Unlike the envelope follower it does not rectify, so it smooths bipolar
// control signals. A disconnected input reads as silence, so the output
// falls to zero.
class Slew extends AudioWorkletProcessor {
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
        this.lastTau = NaN;
        this.coef = 0;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const x = inputs[0] && inputs[0][0];
        const out = outputs[0][0];
        const rise = parameters.rise;
        const fall = parameters.fall;
        for (let i = 0; i < out.length; i++) {
            const target = x ? x[i] : 0;
            const tau = target > this.y
                ? rise[rise.length > 1 ? i : 0]
                : fall[fall.length > 1 ? i : 0];
            if (tau !== this.lastTau) {
                this.lastTau = tau;
                this.coef = Math.exp(-1 / (tau * sampleRate));
            }
            this.y = target + this.coef * (this.y - target);
            out[i] = this.y;
        }
        return true;
    }
}

registerProcessor("slew-processor", Slew);
