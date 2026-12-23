/**
 * Product of input A and the audio-rate parameter `b`, which defaults to 1 so
 * an unconnected B passes A through. With input A unconnected the output is
 * silent.
 *
 * Input 0: A. Output 0: A * b.
 * Messages: { stop: true } ends the processor.
 */
class MulProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [{ name: "b", defaultValue: 1 }];
    }

    constructor() {
        super();
        this.stopped = false;
        this.port.onmessage = (e) => { if (e.data && e.data.stop) this.stopped = true; };
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const output = outputs[0];
        const inputA = inputs[0];
        if (!inputA || inputA.length === 0) return true;
        const b = parameters.b;
        const bStatic = b.length === 1;
        const bFirst = b[0];

        const channelCount = Math.min(inputA.length, output.length);
        for (let channel = 0; channel < channelCount; ++channel) {
            const inputChannel = inputA[channel];
            const outputChannel = output[channel];
            if (!bStatic) {
                for (let i = 0; i < outputChannel.length; ++i) outputChannel[i] = inputChannel[i] * b[i];
            } else if (bFirst === 0) {
                outputChannel.fill(0);
            } else if (bFirst === 1) {
                outputChannel.set(inputChannel);
            } else {
                for (let i = 0; i < outputChannel.length; ++i) outputChannel[i] = inputChannel[i] * bFirst;
            }
        }
        return true;
    }
}

registerProcessor("mul-processor", MulProcessor);
