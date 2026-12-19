// Granular synth processor: a fixed-size pool of grains reads a loaded mono
// sample, each grain windowed by an envelope table computed on the main
// thread (blzr.engine.dsp.envelope) and pushed in via postMessage — this processor
// never calls pow/sqrt in the audio-rate loop. Continuous controls
// (density/scan/grainMs/scanSpray/panSpray) are AudioParams so the blzr graph
// can modulate them (LFO/env/MIDI-CV); per-grain randomization (scan spray,
// pan spray) stays inside process(). Mono, nearest-neighbor sample read — no
// per-grain pitch/rate.
//
// Level is normalised for equal power of uncorrelated grains: each grain is
// scaled by 1 / sqrt(overlap * window energy) when it spawns, never above 1
// (spatial granular synthesis, arXiv 2301.10210). Correlated grains (a tonal
// sample with no scan spray) still add in amplitude, so they rise with the
// square root of the overlap.

const POOL_SIZE = 64;
const ENV_TABLE_SIZE = 1024;
const GRAIN_MESSAGE_INTERVAL = 5; // render quanta between "grains" position posts
const GRAINS_KEY = "grains";
const PAN_TABLE_SIZE = 65;

// Stereo width of grains panned uniformly over [-s, s] with the equal-power
// law: 1 minus the L/R correlation of uncorrelated grains.
function panWidth(s) {
  if (s <= 0) return 0;
  return 1 - (Math.sqrt(1 - s * s) + Math.asin(s) / s) / 2;
}

// Pan range s for each panSpray step, so that the width grows linearly from
// 0 to its full-range value 1 - pi/4.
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
      { name: "panSpray", defaultValue: 0, minValue: 0, maxValue: 1, automationRate: "k-rate" },
    ];
  }

  constructor() {
    super();
        this.stopped = false;

    this._sample = null; // Float32Array, mono
    this._frames = 0;
    this._envTable = new Float32Array(ENV_TABLE_SIZE).fill(1.0);
    this._envEnergy = 1;

    // Grain pool, struct-of-arrays — preallocated, no per-grain objects.
    this._active = new Uint8Array(POOL_SIZE);
    this._srcPos = new Float32Array(POOL_SIZE);
    this._elapsed = new Uint32Array(POOL_SIZE);
    this._total = new Uint32Array(POOL_SIZE);
    this._envStep = new Float32Array(POOL_SIZE);
    this._panL = new Float32Array(POOL_SIZE);
    this._panR = new Float32Array(POOL_SIZE);
    this._gain = new Float32Array(POOL_SIZE);
    this._nextGrain = 0;

    this._spawnAcc = 0;
    this._quantumCount = 0;
    this._positions = new Float32Array(POOL_SIZE);
    this._grainsMsg = { type: GRAINS_KEY, positions: null };
    this._grainListeners = 0;

    this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
      const msg = e.data;
      if (msg.type === "sample") {
        this._sample = msg.data;
        this._frames = msg.frames;
      } else if (msg.type === "envelope") {
        this._envTable = msg.table;
        let sum = 0;
        for (let i = 0; i < msg.table.length; i++) sum += msg.table[i] * msg.table[i];
        this._envEnergy = sum / msg.table.length;
      } else if (msg.key === GRAINS_KEY && msg.type === "subscribe") {
        this._grainListeners++;
      } else if (msg.key === GRAINS_KEY && msg.type === "unsubscribe") {
        this._grainListeners = Math.max(0, this._grainListeners - 1);
      }
    };
  }

  _spawnGrain(scan, scanSpray, panSpray, grainMs, density) {
    if (!this._sample || this._frames === 0) return;

    const idx = this._nextGrain;
    this._nextGrain = (this._nextGrain + 1) % POOL_SIZE;

    const spray = scanSpray > 0 ? (Math.random() * 2 - 1) * scanSpray : 0;
    let startFrac = scan + spray;
    startFrac = startFrac - Math.floor(startFrac); // wrap into [0,1)
    this._srcPos[idx] = startFrac * this._frames;

    const totalSamples = Math.max(1, Math.round((grainMs / 1000) * sampleRate));
    this._total[idx] = totalSamples;
    this._elapsed[idx] = 0;
    this._envStep[idx] = ENV_TABLE_SIZE / totalSamples;

    const overlap = Math.min(POOL_SIZE, density * grainMs / 1000);
    this._gain[idx] = 1 / Math.sqrt(Math.max(1, overlap * this._envEnergy));

    const pan = panSpray > 0 ? (Math.random() * 2 - 1) * panRange(panSpray) : 0;
    this._panL[idx] = Math.sqrt(0.5 * (1 - pan));
    this._panR[idx] = Math.sqrt(0.5 * (1 + pan));
    this._active[idx] = 1;
  }

  process(_inputs, outputs, parameters) {
        if (this.stopped) return false;
    const out = outputs[0];
    const outL = out[0];
    const outR = out.length > 1 ? out[1] : out[0];
    const n = outL.length;

    const density = parameters.density[0];
    const grainMs = parameters.grainMs[0];
    const scanSpray = parameters.scanSpray[0];
    const panSpray = parameters.panSpray[0];
    const scanArr = parameters.scan;
    const scanIsARate = scanArr.length > 1;

    const spawnStep = density / sampleRate;

    for (let i = 0; i < n; i++) {
      const scan = scanIsARate ? scanArr[i] : scanArr[0];

      this._spawnAcc += spawnStep;
      while (this._spawnAcc >= 1) {
        this._spawnAcc -= 1;
        this._spawnGrain(scan, scanSpray, panSpray, grainMs, density);
      }

      let sampleL = 0;
      let sampleR = 0;

      for (let g = 0; g < POOL_SIZE; g++) {
        if (!this._active[g]) continue;

        const total = this._total[g];
        const elapsed = this._elapsed[g];
        if (elapsed >= total) {
          this._active[g] = 0;
          continue;
        }

        let envIdx = (elapsed * this._envStep[g]) | 0;
        if (envIdx >= ENV_TABLE_SIZE) envIdx = ENV_TABLE_SIZE - 1;
        const amp = this._envTable[envIdx] * this._gain[g];

        let pos = this._srcPos[g] | 0; // nearest-neighbor read
        if (pos >= this._frames) pos = this._frames - 1;
        const s = this._sample[pos] * amp;

        sampleL += s * this._panL[g];
        sampleR += s * this._panR[g];

        let next = this._srcPos[g] + 1;
        if (next >= this._frames) next -= this._frames; // loop the source
        this._srcPos[g] = next;
        this._elapsed[g] = elapsed + 1;
      }

      outL[i] = sampleL;
      outR[i] = sampleR;
    }

    this._quantumCount++;
    if (this._grainListeners > 0 && this._quantumCount >= GRAIN_MESSAGE_INTERVAL) {
      this._quantumCount = 0;
      this._postGrainPositions();
    }

    return true;
  }

  // Sent only while a listener has subscribed: the structured clone of
  // postMessage allocates on the audio thread.
  _postGrainPositions() {
    let count = 0;
    for (let g = 0; g < POOL_SIZE; g++) {
      if (this._active[g]) {
        this._positions[count] = this._frames > 0 ? this._srcPos[g] / this._frames : 0;
        count++;
      }
    }
    this._grainsMsg.positions = this._positions.subarray(0, count);
    this.port.postMessage(this._grainsMsg);
  }
}

registerProcessor("granular-processor", GranularProcessor);
