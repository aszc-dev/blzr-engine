// Comparator with hysteresis. The gate output goes to 1 when the input rises
// above threshold + hysteresis / 2 and back to 0 when it falls below
// threshold - hysteresis / 2. The trigger output is 1 for `length` ms from
// each rising edge of the gate; a new edge restarts it.
class Comparator extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "threshold", defaultValue: 0.5, automationRate: "a-rate" },
            { name: "hysteresis", defaultValue: 0.01, minValue: 0, automationRate: "a-rate" },
            { name: "length", defaultValue: 10, minValue: 0, maxValue: 10000, automationRate: "k-rate" }
        ];
    }

    constructor() {
        super();
        this.stopped = false;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
        this.high = false;
        this.remaining = 0;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const x = inputs[0] && inputs[0][0];
        const gate = outputs[0][0];
        const trig = outputs[1][0];
        const thr = parameters.threshold;
        const hys = parameters.hysteresis;
        const trigFrames = Math.max(1, Math.round(parameters.length[0] * sampleRate / 1000));
        for (let i = 0; i < gate.length; i++) {
            const v = x ? x[i] : 0;
            const half = 0.5 * hys[hys.length > 1 ? i : 0];
            const t = thr[thr.length > 1 ? i : 0];
            if (!this.high && v > t + half) {
                this.high = true;
                this.remaining = trigFrames;
            } else if (this.high && v < t - half) {
                this.high = false;
            }
            gate[i] = this.high ? 1 : 0;
            trig[i] = this.remaining > 0 ? 1 : 0;
            if (this.remaining > 0) this.remaining--;
        }
        return true;
    }
}

registerProcessor("comparator-processor", Comparator);
