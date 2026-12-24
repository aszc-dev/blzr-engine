/**
 * ADSR envelope. Gate and trigger are Schmitt triggers that go high at 0.5 and
 * low below 0.25; an unconnected one reads as 0. A rising gate starts the
 * attack and a falling gate starts the release. A rising trigger restarts the
 * attack from the current level. An attack that ends while the gate is low
 * goes straight to the release, so a trigger alone plays a one-shot.
 *
 * "analog" and "exp" attack are RC curves toward a target above 1 that reach 1
 * after `attack` seconds from zero: 1.75 (analog), 1/0.99 (exp). Their decay
 * and release are one-pole approaches that cover 95 % (analog, time = 3 tau)
 * or 99 % (exp, time = ln 100 tau) of the distance in the given time, and the
 * decay keeps following `sustain` with the same time constant. "linear" ramps
 * from 0 to 1 in `attack`, from 1 to `sustain` in `decay` and from the level at
 * release to 0 in `release`, then tracks `sustain` directly.
 *
 * Input 0: gate. Input 1: trigger. Output 0: envelope in [0, 1].
 * Parameters (a-rate): attack, decay, release in seconds; sustain level.
 * Options: processorOptions.shape, "analog" (default), "exp" or "linear".
 * Messages: { stop: true } ends the processor; { shape } switches the shape.
 */
const HIGH = 0.5;
const LOW = 0.25;
const IDLE = 0;
const ATTACK = 1;
const DECAY = 2;
const SUSTAIN = 3;
const RELEASE = 4;
const SILENT = 1e-5;
const EPSILON = 1e-9;
// Times arrive as float32, which would otherwise delay the peak by a sample.
const PEAK = 1 - 1e-6;

const ANALOG = { attackTarget: 1.75, fallExponent: -3 };
const EXPONENTIAL = { attackTarget: 1 / 0.99, fallExponent: Math.log(0.01) };

class AdsrProcessor extends AudioWorkletProcessor {
    static get parameterDescriptors() {
        return [
            { name: "attack", defaultValue: 0.01, minValue: 0.0005, maxValue: 20, automationRate: "a-rate" },
            { name: "decay", defaultValue: 0.2, minValue: 0.0005, maxValue: 30, automationRate: "a-rate" },
            { name: "sustain", defaultValue: 0.7, minValue: 0, maxValue: 1, automationRate: "a-rate" },
            { name: "release", defaultValue: 0.3, minValue: 0.0005, maxValue: 30, automationRate: "a-rate" }
        ];
    }

    constructor(options) {
        super();
        this.stopped = false;
        this.stage = IDLE;
        this.y = 0;
        this.gateHigh = false;
        this.trigHigh = false;
        this.releaseFrom = 0;
        this.setShape(options?.processorOptions?.shape || "analog");
        this.port.onmessage = (e) => {
            if (e.data && e.data.stop) { this.stopped = true; return; }
            if (e.data && e.data.shape) this.setShape(e.data.shape);
        };
    }

    setShape(shape) {
        const curve = shape === "exp" ? EXPONENTIAL : ANALOG;
        this.linear = shape === "linear";
        this.attackTarget = curve.attackTarget;
        this.attackExponent = Math.log((curve.attackTarget - 1) / curve.attackTarget);
        this.fallExponent = curve.fallExponent;
        this.lastAttack = NaN;
        this.attackCoef = 0;
        this.lastDecay = NaN;
        this.decayCoef = 0;
        this.lastRelease = NaN;
        this.releaseCoef = 0;
    }

    process(inputs, outputs, parameters) {
        if (this.stopped) return false;
        const out = outputs[0]?.[0];
        if (!out) return true;
        const gate = inputs[0]?.[0];
        const trig = inputs[1]?.[0];
        if (this.stage === IDLE && !gate && !trig) {
            this.gateHigh = false;
            this.trigHigh = false;
            out.fill(0);
            return true;
        }

        const attack = parameters.attack;
        const decay = parameters.decay;
        const sustain = parameters.sustain;
        const release = parameters.release;
        const attackStep = attack.length > 1 ? 1 : 0;
        const decayStep = decay.length > 1 ? 1 : 0;
        const sustainStep = sustain.length > 1 ? 1 : 0;
        const releaseStep = release.length > 1 ? 1 : 0;
        const linear = this.linear;
        let stage = this.stage;
        let y = this.y;
        let gateHigh = this.gateHigh;
        let trigHigh = this.trigHigh;

        for (let i = 0; i < out.length; i++) {
            const g = gate ? gate[i] : 0;
            const t = trig ? trig[i] : 0;

            if (!gateHigh && g >= HIGH) {
                gateHigh = true;
                stage = ATTACK;
            } else if (gateHigh && g < LOW) {
                gateHigh = false;
                stage = RELEASE;
                this.releaseFrom = y;
            }
            if (!trigHigh && t >= HIGH) {
                trigHigh = true;
                stage = ATTACK;
            } else if (trigHigh && t < LOW) {
                trigHigh = false;
            }

            if (stage === ATTACK) {
                const time = attack[i * attackStep];
                if (linear) {
                    y += 1 / (time * sampleRate);
                } else {
                    if (time !== this.lastAttack) {
                        this.lastAttack = time;
                        this.attackCoef = Math.exp(this.attackExponent / (time * sampleRate));
                    }
                    y = this.attackTarget + this.attackCoef * (y - this.attackTarget);
                }
                if (y >= PEAK) {
                    y = 1;
                    if (gateHigh) {
                        stage = DECAY;
                    } else {
                        stage = RELEASE;
                        this.releaseFrom = 1;
                    }
                }
            } else if (stage === DECAY) {
                const level = sustain[i * sustainStep];
                const time = decay[i * decayStep];
                if (linear) {
                    y -= (1 - level) / (time * sampleRate);
                    if (y <= level + EPSILON) {
                        y = level;
                        stage = SUSTAIN;
                    }
                } else {
                    if (time !== this.lastDecay) {
                        this.lastDecay = time;
                        this.decayCoef = Math.exp(this.fallExponent / (time * sampleRate));
                    }
                    y = level + this.decayCoef * (y - level);
                    if (Math.abs(y - level) < EPSILON) y = level;
                }
            } else if (stage === SUSTAIN) {
                y = sustain[i * sustainStep];
                if (!linear) stage = DECAY;
            } else if (stage === RELEASE) {
                const time = release[i * releaseStep];
                if (linear) {
                    y -= this.releaseFrom / (time * sampleRate);
                    if (y <= EPSILON) y = 0;
                } else {
                    if (time !== this.lastRelease) {
                        this.lastRelease = time;
                        this.releaseCoef = Math.exp(this.fallExponent / (time * sampleRate));
                    }
                    y *= this.releaseCoef;
                    if (y < SILENT) y = 0;
                }
                if (y === 0) stage = IDLE;
            }
            out[i] = y;
        }

        this.stage = stage;
        this.y = y;
        this.gateHigh = gateHigh;
        this.trigHigh = trigHigh;
        return true;
    }
}

registerProcessor("adsr-processor", AdsrProcessor);
