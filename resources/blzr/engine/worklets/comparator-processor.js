/**
 * Comparator with hysteresis. The gate goes to 1 when the input rises above
 * threshold + hysteresis / 2 and back to 0 when it falls below
 * threshold - hysteresis / 2. The trigger is 1 for `length` ms from each
 * rising edge of the gate; a new edge restarts it. An unconnected input reads
 * as silence.
 *
 * Input 0: signal. Output 0: gate. Output 1: trigger.
 * Parameters: threshold and hysteresis (a-rate), length in ms (k-rate).
 * Messages: { stop: true } ends the processor.
 */
class ComparatorProcessor extends AudioWorkletProcessor {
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
        this.msToFrames = sampleRate / 1000;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const input = inputs[0]?.[0];
        const gate = outputs[0]?.[0];
        const trig = outputs[1]?.[0];
        if (!gate) return true;
        const threshold = parameters.threshold;
        const hysteresis = parameters.hysteresis;
        const thresholdStep = threshold.length > 1 ? 1 : 0;
        const hysteresisStep = hysteresis.length > 1 ? 1 : 0;
        const trigFrames = Math.max(1, Math.round(parameters.length[0] * this.msToFrames));
        let high = this.high;
        let remaining = this.remaining;

        for (let i = 0; i < gate.length; i++) {
            const v = input ? input[i] : 0;
            const half = 0.5 * hysteresis[i * hysteresisStep];
            const t = threshold[i * thresholdStep];
            if (!high && v > t + half) {
                high = true;
                remaining = trigFrames;
            } else if (high && v < t - half) {
                high = false;
            }
            gate[i] = high ? 1 : 0;
            if (trig) trig[i] = remaining > 0 ? 1 : 0;
            if (remaining > 0) remaining--;
        }

        this.high = high;
        this.remaining = remaining;
        return true;
    }
}

registerProcessor("comparator-processor", ComparatorProcessor);
