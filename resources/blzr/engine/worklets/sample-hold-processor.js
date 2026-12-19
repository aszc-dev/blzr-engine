// Sample and hold. Input 0 is the signal, input 1 the trigger. The trigger is
// a Schmitt trigger: it goes high at 0.5 and low below 0.25, so a noisy or
// slow edge fires once. "sample" mode takes the signal at each rising edge;
// "track" mode follows the signal while the trigger is high and holds the
// last value while it is low. An unplugged input reads as silence.
const HIGH = 0.5;
const LOW = 0.25;

class SampleHold extends AudioWorkletProcessor {
    constructor(options) {
        super();
        this.stopped = false;
        this.track = false;
        this.high = false;
        this.held = 0;
        this.setMode((options && options.processorOptions && options.processorOptions.mode) || "sample");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && e.data.mode) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        this.track = mode === "track";
    }

    process(inputs, outputs) {
        if (this.stopped) return false;
        const x = inputs[0] && inputs[0][0];
        const trig = inputs[1] && inputs[1][0];
        const out = outputs[0][0];
        for (let i = 0; i < out.length; i++) {
            const t = trig ? trig[i] : 0;
            const rising = !this.high && t >= HIGH;
            if (rising) this.high = true;
            else if (this.high && t < LOW) this.high = false;
            if (rising || (this.track && this.high)) this.held = x ? x[i] : 0;
            out[i] = this.held;
        }
        return true;
    }
}

registerProcessor("sample-hold-processor", SampleHold);
