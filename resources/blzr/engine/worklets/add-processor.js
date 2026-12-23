/**
 * Sum of input A and the audio-rate parameter `b`. With input A unconnected
 * the output is `b` alone, so the node still works as a constant.
 *
 * Input 0: A. Output 0: A + b.
 * Messages: { stop: true } ends the processor.
 */
class AddProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [{ name: "b", defaultValue: 0 }];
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
        const b = parameters.b;
        const bStatic = b.length === 1;
        const bFirst = b[0];

        if (!inputA || inputA.length === 0) {
            for (let channel = 0; channel < output.length; ++channel) {
                const outputChannel = output[channel];
                if (bStatic) outputChannel.fill(bFirst);
                else outputChannel.set(b);
            }
            return true;
        }

        const channelCount = Math.min(inputA.length, output.length);
        for (let channel = 0; channel < channelCount; ++channel) {
            const inputChannel = inputA[channel];
            const outputChannel = output[channel];
            if (!bStatic) {
                for (let i = 0; i < outputChannel.length; ++i) outputChannel[i] = inputChannel[i] + b[i];
            } else if (bFirst === 0) {
                outputChannel.set(inputChannel);
            } else {
                for (let i = 0; i < outputChannel.length; ++i) outputChannel[i] = inputChannel[i] + bFirst;
            }
        }
        return true;
    }
}

registerProcessor("add-processor", AddProcessor);
