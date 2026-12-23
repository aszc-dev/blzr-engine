/**
 * Sample and hold. The trigger is a Schmitt trigger that goes high at 0.5 and
 * low below 0.25, so a noisy or slow edge fires once. "sample" mode takes the
 * signal at each rising edge; "track" mode follows the signal while the
 * trigger is high and holds the last value while it is low. An unconnected
 * input reads as silence.
 *
 * Input 0: signal. Input 1: trigger. Output 0: held value.
 * Options: processorOptions.mode, "sample" (default) or "track".
 * Messages: { stop: true } ends the processor; { mode } switches the mode.
 */
const HIGH = 0.5;
const LOW = 0.25;

class SampleHoldProcessor extends AudioWorkletProcessor {
    constructor(options) {
        super();
        this.stopped = false;
        this.track = false;
        this.high = false;
        this.held = 0;
        this.setMode(options?.processorOptions?.mode || "sample");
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
        const input = inputs[0]?.[0];
        const trigger = inputs[1]?.[0];
        const out = outputs[0]?.[0];
        if (!out) return true;
        if (!trigger) {
            this.high = false;
            out.fill(this.held);
            return true;
        }
        const track = this.track;
        let high = this.high;
        let held = this.held;

        for (let i = 0; i < out.length; i++) {
            const t = trigger[i];
            const rising = !high && t >= HIGH;
            if (rising) high = true;
            else if (high && t < LOW) high = false;
            if (rising || (track && high)) held = input ? input[i] : 0;
            out[i] = held;
        }

        this.high = high;
        this.held = held;
        return true;
    }
}

registerProcessor("sample-hold-processor", SampleHoldProcessor);
