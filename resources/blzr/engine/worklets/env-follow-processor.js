/**
 * Envelope follower: full-wave rectifier into a one-pole lowpass with
 * separate attack and release time constants, so the output tracks the
 * smoothed magnitude of the input. An unconnected input reads as silence and
 * the output releases to zero.
 *
 * Input 0: signal. Output 0: envelope.
 * Parameters (a-rate, seconds): attack, release. Time constants are one-pole
 * taus, so a 10-90 % rise takes 2.2 tau.
 * Messages: { stop: true } ends the processor.
 */
class EnvelopeFollowerProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "attack", defaultValue: 0.005, minValue: 0.0001, maxValue: 1, automationRate: "a-rate" },
            { name: "release", defaultValue: 0.050, minValue: 0.0001, maxValue: 5, automationRate: "a-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
        this.env = 0;
        this.lastAttack = NaN;
        this.attackCoef = 0;
        this.lastRelease = NaN;
        this.releaseCoef = 0;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const out = outputs[0]?.[0];
        if (!out) return true;
        const attack = parameters.attack;
        const release = parameters.release;
        const attackStep = attack.length > 1 ? 1 : 0;
        const releaseStep = release.length > 1 ? 1 : 0;
        const minusInvRate = -1 / sampleRate;
        let env = this.env;

        for (let i = 0; i < out.length; i++) {
            const x = input ? Math.abs(input[i]) : 0;
            let coef;
            if (x > env) {
                const tau = attack[i * attackStep];
                if (tau !== this.lastAttack) {
                    this.lastAttack = tau;
                    this.attackCoef = Math.exp(minusInvRate / tau);
                }
                coef = this.attackCoef;
            } else {
                const tau = release[i * releaseStep];
                if (tau !== this.lastRelease) {
                    this.lastRelease = tau;
                    this.releaseCoef = Math.exp(minusInvRate / tau);
                }
                coef = this.releaseCoef;
            }
            env = coef * env + (1 - coef) * x;
            out[i] = env;
        }

        if (Math.abs(env) < 1e-30) env = 0;
        this.env = env;
        return true;
    }
}

registerProcessor("env-follow-processor", EnvelopeFollowerProcessor);
