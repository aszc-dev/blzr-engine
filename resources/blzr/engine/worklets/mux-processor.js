/**
 * Four-way selector and crossfader. "fade" weights each input by
 * max(0, 1 - |select - n|), so select crossfades linearly between neighbours.
 * "step" plays the input round(select) and ramps the weights over 1 ms on a
 * change, keeping their sum at 1. An unconnected input reads as silence; a
 * mono input feeds both output channels.
 *
 * Inputs 0-3: in0-in3. Output 0: stereo mix.
 * Parameters (a-rate): select, 0 to 3.
 * Options: processorOptions.mode, "fade" (default) or "step".
 * Messages: { stop: true } ends the processor; { mode } switches the mode.
 */
const INPUTS = 4;
const SWITCH_SECONDS = 0.001;

class MuxProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [{ name: "select", defaultValue: 0, minValue: 0, maxValue: 3, automationRate: "a-rate" }];
    }

    constructor(options) {
        super();
        this.stopped = false;
        this.weights = new Float64Array(INPUTS);
        this.started = false;
        this.rampStep = 1 / (SWITCH_SECONDS * sampleRate);
        this.setMode(options?.processorOptions?.mode || "fade");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && e.data.mode) this.setMode(e.data.mode);
        };
    }

    setMode(mode) {
        this.step = mode === "step";
    }

    ramp(target) {
        const weights = this.weights;
        const rest = 1 - weights[target];
        if (rest <= 0) return;
        const next = rest - this.rampStep > 1e-9 ? rest - this.rampStep : 0;
        const scale = next / rest;
        for (let n = 0; n < INPUTS; n++) weights[n] *= scale;
        weights[target] = 1 - next;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const output = outputs[0];
        if (!output || output.length === 0) return true;
        const select = parameters.select;
        const selectStep = select.length > 1 ? 1 : 0;
        const weights = this.weights;
        const frames = output[0].length;

        if (!this.started) {
            this.started = true;
            if (this.step) weights[Math.round(select[0])] = 1;
        }

        for (let i = 0; i < frames; i++) {
            const s = select[i * selectStep];
            if (this.step) {
                this.ramp(Math.round(s));
            } else {
                for (let n = 0; n < INPUTS; n++) weights[n] = Math.max(0, 1 - Math.abs(s - n));
            }
            for (let c = 0; c < output.length; c++) {
                let sum = 0;
                for (let n = 0; n < INPUTS; n++) {
                    const input = inputs[n];
                    if (input && input.length > 0) sum += weights[n] * input[c < input.length ? c : 0][i];
                }
                output[c][i] = sum;
            }
        }
        return true;
    }
}

registerProcessor("mux-processor", MuxProcessor);
