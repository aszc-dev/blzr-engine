/**
 * Granular processor: a fixed pool of grains reads a loaded mono sample
 * (nearest-neighbour, looped, no per-grain pitch), each grain windowed by an
 * envelope table computed on the main thread (blzr.engine.dsp.envelope), so
 * the audio loop never calls pow or sqrt. Scan spray and pan spray draw from a
 * seedable mulberry32 generator.
 *
 * Level is normalised for equal power of uncorrelated grains: each grain is
 * scaled by 1 / sqrt(overlap * window energy) when it spawns, never above 1
 * (spatial granular synthesis, arXiv 2301.10210). Correlated grains (a tonal
 * sample with no scan spray) still add in amplitude, so they rise with the
 * square root of the overlap. Pan follows the equal-power law; with a mono
 * output the two channels are averaged.
 *
 * No inputs. Output 0: mono or stereo.
 * Parameters: scan (a-rate, 0..1), density in grains per second, grainMs,
 * scanSpray and panSpray (k-rate).
 * Options: processorOptions.seed, an integer; without one each instance
 * starts from Math.random.
 * Messages: { stop: true } ends the processor; { type: "sample", data,
 * frames } loads the source; { type: "envelope", table } sets the window;
 * { key: "grains", type: "subscribe" | "unsubscribe" } controls the grain
 * position posts, sent every 5 render quanta while subscribed.
 */
const POOL_SIZE = 64;
const GRAIN_MESSAGE_INTERVAL = 5;
const GRAINS_KEY = "grains";
const PAN_TABLE_SIZE = 65;

function panWidth(s) {
    if (s <= 0) return 0;
    return 1 - (Math.sqrt(1 - s * s) + Math.asin(s) / s) / 2;
}

function designPanRanges() {
    const table = new Float32Array(PAN_TABLE_SIZE);
    const full = panWidth(1);
    for (let i = 0; i < PAN_TABLE_SIZE; i++) {
        const target = full * i / (PAN_TABLE_SIZE - 1);
        let lo = 0;
        let hi = 1;
        for (let n = 0; n < 40; n++) {
            const mid = (lo + hi) / 2;
            if (panWidth(mid) < target) lo = mid; else hi = mid;
        }
        table[i] = (lo + hi) / 2;
    }
    return table;
}

const PAN_RANGES = designPanRanges();

function panRange(panSpray) {
    const x = Math.min(1, Math.max(0, panSpray)) * (PAN_TABLE_SIZE - 1);
    const i = Math.min(PAN_TABLE_SIZE - 2, x | 0);
    const f = x - i;
    return PAN_RANGES[i] + f * (PAN_RANGES[i + 1] - PAN_RANGES[i]);
}

class GranularProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "density", defaultValue: 20, minValue: 0, maxValue: 200, automationRate: "k-rate" },
            { name: "scan", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "grainMs", defaultValue: 80, minValue: 5, maxValue: 500, automationRate: "k-rate" },
            { name: "scanSpray", defaultValue: 0, minValue: 0, maxValue: 0.5, automationRate: "k-rate" },
            { name: "panSpray", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "k-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        const seed = options?.processorOptions?.seed;
        this.rng = seed !== undefined ? seed >>> 0 : (Math.random() * 4294967296) >>> 0;

        this.sample = null;
        this.frames = 0;
        this.envTable = new Float32Array(1024).fill(1);
        this.envEnergy = 1;

        this.active = new Uint8Array(POOL_SIZE);
        this.srcPos = new Uint32Array(POOL_SIZE);
        this.elapsed = new Uint32Array(POOL_SIZE);
        this.total = new Uint32Array(POOL_SIZE);
        this.envStep = new Float32Array(POOL_SIZE);
        this.gainL = new Float32Array(POOL_SIZE);
        this.gainR = new Float32Array(POOL_SIZE);
        this.start = new Uint32Array(POOL_SIZE);
        this.nextGrain = 0;

        this.spawnAcc = 0;
        this.quantumCount = 0;
        this.positions = new Float32Array(POOL_SIZE);
        this.grainsMessage = { type: GRAINS_KEY, positions: null };
        this.grainListeners = 0;

        this.port.onmessage = (e) => {
            const msg = e.data;
            if (!msg) return;
            if (msg.stop) { this.stopped = true; return; }
            if (msg.type === "sample") {
                this.sample = msg.data;
                this.frames = msg.frames;
            } else if (msg.type === "envelope") {
                this.envTable = msg.table;
                let sum = 0;
                for (let i = 0; i < msg.table.length; i++) sum += msg.table[i] * msg.table[i];
                this.envEnergy = sum / msg.table.length;
            } else if (msg.key === GRAINS_KEY && msg.type === "subscribe") {
                this.grainListeners++;
            } else if (msg.key === GRAINS_KEY && msg.type === "unsubscribe") {
                this.grainListeners = Math.max(0, this.grainListeners - 1);
            }
        };
    }

    random() {
        let s = (this.rng + 0x6D2B79F5) | 0;
        this.rng = s;
        let t = Math.imul(s ^ (s >>> 15), 1 | s);
        t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
        return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    }

    spawnGrain(at, scan, scanSpray, panSpray, grainMs, density, outL, outR, mono) {
        if (!this.sample || this.frames === 0) return;

        const idx = this.nextGrain;
        this.nextGrain = idx === POOL_SIZE - 1 ? 0 : idx + 1;
        if (this.active[idx]) this.renderGrain(idx, this.start[idx], at, outL, outR, mono);

        const spray = scanSpray > 0 ? (this.random() * 2 - 1) * scanSpray : 0;
        const startFrac = scan + spray;
        const wrapped = startFrac - Math.floor(startFrac);
        this.srcPos[idx] = Math.min(this.frames - 1, wrapped * this.frames);

        const totalSamples = Math.max(1, Math.round((grainMs / 1000) * sampleRate));
        this.total[idx] = totalSamples;
        this.elapsed[idx] = 0;
        this.envStep[idx] = this.envTable.length / totalSamples;

        const overlap = Math.min(POOL_SIZE, density * grainMs / 1000);
        const gain = 1 / Math.sqrt(Math.max(1, overlap * this.envEnergy));
        if (panSpray > 0) {
            const pan = (this.random() * 2 - 1) * panRange(panSpray);
            this.gainL[idx] = gain * Math.sqrt(0.5 * (1 - pan));
            this.gainR[idx] = gain * Math.sqrt(0.5 * (1 + pan));
        } else {
            this.gainL[idx] = gain * Math.SQRT1_2;
            this.gainR[idx] = gain * Math.SQRT1_2;
        }
        this.start[idx] = at;
        this.active[idx] = 1;
    }

    renderGrain(g, from, to, outL, outR, mono) {
        const sample = this.sample;
        const frames = this.frames;
        const env = this.envTable;
        const envMax = env.length - 1;
        const envStep = this.envStep[g];
        const total = this.total[g];
        let elapsed = this.elapsed[g];
        let pos = Math.min(this.srcPos[g], frames - 1);
        const gl = mono ? 0.5 * (this.gainL[g] + this.gainR[g]) : this.gainL[g];
        const gr = this.gainR[g];
        let i = from;
        const end = Math.min(to, from + (total - elapsed));

        while (i < end) {
            const chunkEnd = Math.min(end, i + (frames - pos));
            if (mono) {
                for (; i < chunkEnd; i++, pos++, elapsed++) {
                    const envIdx = (elapsed * envStep) | 0;
                    outL[i] += sample[pos] * env[envIdx > envMax ? envMax : envIdx] * gl;
                }
            } else {
                for (; i < chunkEnd; i++, pos++, elapsed++) {
                    const envIdx = (elapsed * envStep) | 0;
                    const s = sample[pos] * env[envIdx > envMax ? envMax : envIdx];
                    outL[i] += s * gl;
                    outR[i] += s * gr;
                }
            }
            if (pos >= frames) pos = 0;
        }

        this.srcPos[g] = pos;
        this.elapsed[g] = elapsed;
        if (elapsed >= total) this.active[g] = 0;
    }

    process(_inputs, outputs, parameters) {
        if (this.stopped) return false;
        const outL = outputs[0]?.[0];
        if (!outL) return true;
        const mono = outputs[0].length < 2;
        const outR = mono ? outL : outputs[0][1];
        const n = outL.length;
        outL.fill(0);
        if (!mono) outR.fill(0);

        const density = parameters.density[0];
        const grainMs = parameters.grainMs[0];
        const scanSpray = parameters.scanSpray[0];
        const panSpray = parameters.panSpray[0];
        const scan = parameters.scan;
        const scanStep = scan.length > 1 ? 1 : 0;
        const spawnStep = density / sampleRate;
        let acc = this.spawnAcc;

        for (let i = 0; i < n; i++) {
            acc += spawnStep;
            while (acc >= 1) {
                acc -= 1;
                this.spawnGrain(i, scan[i * scanStep], scanSpray, panSpray, grainMs, density, outL, outR, mono);
            }
        }
        this.spawnAcc = acc;

        for (let g = 0; g < POOL_SIZE; g++) {
            if (!this.active[g]) continue;
            this.renderGrain(g, this.start[g], n, outL, outR, mono);
            this.start[g] = 0;
        }

        this.quantumCount++;
        if (this.grainListeners > 0 && this.quantumCount >= GRAIN_MESSAGE_INTERVAL) {
            this.quantumCount = 0;
            this.postGrainPositions();
        }
        return true;
    }

    postGrainPositions() {
        let count = 0;
        for (let g = 0; g < POOL_SIZE; g++) {
            if (this.active[g]) {
                this.positions[count] = this.frames > 0 ? this.srcPos[g] / this.frames : 0;
                count++;
            }
        }
        this.grainsMessage.positions = this.positions.subarray(0, count);
        this.port.postMessage(this.grainsMessage);
    }
}

registerProcessor("granular-processor", GranularProcessor);
