// Renders each worklet in plain Node and prints its cost as a percentage of
// real time. Usage: node scripts/bench-worklets.mjs [seconds] [name-filter]

import { existsSync, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";

const dir = process.env.WORKLET_DIR ?? join(dirname(fileURLToPath(import.meta.url)), "../resources/blzr/engine/worklets");
const SAMPLE_RATE = 48000;
const QUANTUM = 128;
const seconds = Number(process.argv[2] ?? 4);
const filter = process.argv[3];

const Base = class {
    constructor() {
        this.port = { onmessage: null, postMessage() {} };
    }
};

function load(file) {
    let registered;
    const source = readFileSync(join(dir, file), "utf8");
    new Function("AudioWorkletProcessor", "registerProcessor", "sampleRate", "Math", source)(
        Base, (name, cls) => { registered = cls; }, SAMPLE_RATE, Math);
    return registered;
}

const sine = (frequency, amplitude) => {
    const out = new Float32Array(SAMPLE_RATE * seconds);
    for (let i = 0; i < out.length; i++) out[i] = amplitude * Math.sin(2 * Math.PI * frequency * i / SAMPLE_RATE);
    return out;
};

const audio = sine(220, 0.5);
const control = sine(3, 1);
const gate = Float32Array.from(control, (v) => (v > 0 ? 1 : 0));
const grainSource = Float32Array.from({ length: SAMPLE_RATE }, (_, i) => Math.sin(i * 0.05) * 0.5);

const cases = [
    { label: "vco (5 outs)", file: "vco-processor.js", outputs: [1, 1, 1, 1, 1], inputs: [null, null] },
    { label: "vco (saw only)", file: "vco-processor.js", outputs: [1, 1, 1, 1, 1], inputs: [null, null], messages: [{ activeOutputs: 1 }] },
    { label: "svf (lp)", file: "svf-processor.js", outputs: [1, 1, 1, 1], inputs: [audio], messages: [{ activeOutputs: 1 }] },
    { label: "svf (lp, drive 8, res .8)", file: "svf-processor.js", outputs: [1, 1, 1, 1], inputs: [audio], messages: [{ activeOutputs: 1 }], params: { drive: 8, resonance: 0.8 } },
    { label: "svf (all)", file: "svf-processor.js", outputs: [1, 1, 1, 1], inputs: [audio] },
    { label: "svf-hplp", file: "svf-hplp-processor.js", outputs: [1], inputs: [audio], params: { hpFrequency: 100, lpFrequency: 800 } },
    { label: "ladder diode", file: "ladder-processor.js", outputs: [1], inputs: [audio], options: { mode: "diode" } },
    { label: "ladder ota", file: "ladder-processor.js", outputs: [1], inputs: [audio], options: { mode: "ota" } },
    { label: "ladder transistor", file: "ladder-processor.js", outputs: [1], inputs: [audio], options: { mode: "transistor" } },
    { label: "korg35 lowpass", file: "korg35-processor.js", outputs: [1], inputs: [audio], options: { mode: "lowpass" } },
    { label: "korg35 highpass", file: "korg35-processor.js", outputs: [1], inputs: [audio], options: { mode: "highpass" } },
    { label: "noise white", file: "noise-processor.js", outputs: [1], inputs: [], options: { type: "white" } },
    { label: "noise pink", file: "noise-processor.js", outputs: [1], inputs: [], options: { type: "pink" } },
    { label: "noise brown", file: "noise-processor.js", outputs: [1], inputs: [], options: { type: "brown" } },
    { label: "granular", file: "granular-processor.js", outputs: [2], inputs: [], messages: [{ type: "sample", data: grainSource, frames: grainSource.length }], params: { density: 100, panSpray: 0.5, scanSpray: 0.3 } },
    { label: "slew", file: "slew-processor.js", outputs: [1], inputs: [control] },
    { label: "env-follow", file: "env-follow-processor.js", outputs: [1], inputs: [audio] },
    { label: "comparator", file: "comparator-processor.js", outputs: [1, 1], inputs: [control] },
    { label: "sample-hold", file: "sample-hold-processor.js", outputs: [1], inputs: [audio, gate] },
    { label: "add", file: "add-processor.js", outputs: [1], inputs: [audio, control] },
    { label: "mul", file: "mul-processor.js", outputs: [1], inputs: [audio, control] }
];

function run({ file, outputs, inputs, options, messages = [], params = {} }) {
    const cls = load(file);
    const descriptors = cls.parameterDescriptors ?? [];
    const proc = new cls({
        numberOfInputs: inputs.length,
        numberOfOutputs: outputs.length,
        outputChannelCount: outputs,
        processorOptions: options
    });
    for (const m of messages) proc.port.onmessage?.({ data: m });
    const parameters = {};
    for (const d of descriptors) parameters[d.name] = Float32Array.of(params[d.name] ?? d.defaultValue ?? 0);
    const outBuffers = outputs.map((c) => Array.from({ length: c }, () => new Float32Array(QUANTUM)));
    const frames = SAMPLE_RATE * seconds;
    const inputViews = (start) => inputs.map((ch) => (ch ? [ch.subarray(start, start + QUANTUM)] : []));
    const t0 = process.cpuUsage();
    for (let start = 0; start < frames; start += QUANTUM) {
        proc.process(inputViews(start), outBuffers, parameters);
    }
    const used = process.cpuUsage(t0);
    const elapsed = (used.user + used.system) / 1e6;
    return (100 * elapsed) / seconds;
}

for (const c of cases) {
    if (filter && !c.label.includes(filter)) continue;
    if (!existsSync(join(dir, c.file))) continue;
    run(c);
    const samples = Array.from({ length: 5 }, () => run(c));
    console.log(`${c.label.padEnd(30)} ${Math.min(...samples).toFixed(3).padStart(8)} % RT`);
}
