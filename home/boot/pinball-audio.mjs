// Procedural "Techno Space Future" Web Audio synth for pinball.
// Off by default; AudioContext is only created once the user enables sound.

const D_MINOR_PENT = [587.33, 698.46, 783.99, 880.0, 1046.5, 1174.66]; // D5 F5 G5 A5 C6 D6
const ARP_NOTES = [73.42, 110.0, 87.31, 130.81, 98.0, 116.54, 110.0, 146.83]; // D2 A2 F2 C3 G2 Bb2 A2 D3

export function createPinballAudio() {
  let ctx = null;
  let master = null;
  let enabled = false;
  let playing = false;
  let arpTimer = 0;
  let arpStep = 0;

  function ensureContext() {
    if (ctx) {
      if (ctx.state === "suspended") ctx.resume().catch(() => {});
      return ctx;
    }
    const AC = window.AudioContext || window.webkitAudioContext;
    if (!AC) return null;
    ctx = new AC();
    master = ctx.createGain();
    master.gain.value = 0.28;
    master.connect(ctx.destination);
    return ctx;
  }

  function tone(type, f0, f1, dur, gainVal, delay = 0, filterFreq = 0) {
    if (!enabled) return;
    const c = ensureContext();
    if (!c || !master) return;
    const t0 = c.currentTime + delay;
    const osc = c.createOscillator();
    const g = c.createGain();
    osc.type = type;
    osc.frequency.setValueAtTime(f0, t0);
    if (f1 !== f0) {
      osc.frequency.exponentialRampToValueAtTime(Math.max(24, f1), t0 + dur);
    }

    g.gain.setValueAtTime(0.0001, t0);
    g.gain.linearRampToValueAtTime(gainVal, t0 + 0.008);
    g.gain.exponentialRampToValueAtTime(0.0001, t0 + dur);

    if (filterFreq > 0) {
      const flt = c.createBiquadFilter();
      flt.type = "lowpass";
      flt.frequency.setValueAtTime(filterFreq, t0);
      flt.Q.value = 4.2;
      osc.connect(flt);
      flt.connect(g);
    } else {
      osc.connect(g);
    }

    g.connect(master);
    osc.start(t0);
    osc.stop(t0 + dur + 0.02);
  }

  function startArp() {
    if (arpTimer || !enabled || !playing) return;
    // Subtle 124 BPM 16th-note techno space sub-arpeggio (~121ms/step)
    arpTimer = window.setInterval(() => {
      if (!enabled || !playing) {
        stopArp();
        return;
      }
      const freq = ARP_NOTES[arpStep % ARP_NOTES.length];
      const accent = arpStep % 4 === 0;
      const cut = accent ? 640 : 380;
      tone("sawtooth", freq, freq * 0.995, 0.11, accent ? 0.11 : 0.065, 0, cut);
      if (arpStep % 8 === 0) {
        // Soft cosmic kick pulse
        tone("sine", 115, 42, 0.12, 0.16);
      }
      arpStep = (arpStep + 1) % 32;
    }, 121);
  }

  function stopArp() {
    if (arpTimer) {
      clearInterval(arpTimer);
      arpTimer = 0;
    }
  }

  function play(kind, combo = 1) {
    if (!enabled) return;
    const idx = Math.max(0, Math.min(D_MINOR_PENT.length - 1, (combo | 0) - 1));

    if (kind === "flipper") {
      tone("triangle", 190, 440, 0.065, 0.24, 0, 1800);
      tone("sine", 110, 65, 0.045, 0.16);
    } else if (kind === "launch") {
      // Plasma railgun rising whoosh
      tone("sawtooth", 130, 880, 0.28, 0.22, 0, 2200);
      tone("triangle", 260, 1180, 0.24, 0.14, 0.03);
      tone("sine", 95, 48, 0.16, 0.24);
    } else if (kind === "word") {
      // Crystalline D-minor space blip climbing with combo
      const f = D_MINOR_PENT[idx];
      tone("sine", f, f * 1.015, 0.11, 0.22);
      tone("triangle", f * 2, f * 1.5, 0.075, 0.09);
    } else if (kind === "bumper") {
      // Resonant laser pop bumper
      tone("sine", 540, 130, 0.13, 0.30);
      tone("square", 780, 390, 0.09, 0.11, 0, 2400);
    } else if (kind === "slingshot") {
      tone("sawtooth", 310, 720, 0.08, 0.16, 0, 2000);
    } else if (kind === "tunnel") {
      // Warp portal phase sweep down then shimmering up
      tone("sine", 780, 170, 0.22, 0.22);
      tone("triangle", 210, 960, 0.26, 0.18, 0.14, 2600);
      tone("sine", 880, 1320, 0.18, 0.14, 0.26);
    } else if (kind === "mascot") {
      // Jackpot +500 space fanfare arpeggio
      const chord = [587.33, 698.46, 880.0, 1174.66, 1396.91];
      for (let i = 0; i < chord.length; i++) {
        tone("sawtooth", chord[i], chord[i] * 1.005, 0.24, 0.15, i * 0.055, 3200);
        tone("sine", chord[i] * 0.5, chord[i] * 0.5, 0.28, 0.16, i * 0.055);
      }
    } else if (kind === "drain") {
      tone("sawtooth", 320, 72, 0.32, 0.20, 0, 900);
      tone("sine", 160, 52, 0.30, 0.18);
    } else if (kind === "gameover") {
      tone("sawtooth", 220, 210, 0.20, 0.18, 0.0, 800);
      tone("sawtooth", 174.61, 168, 0.22, 0.18, 0.18, 700);
      tone("sawtooth", 146.83, 130, 0.38, 0.22, 0.36, 620);
    } else if (kind === "start") {
      tone("triangle", 293.66, 293.66, 0.16, 0.18, 0.0);
      tone("triangle", 440.0, 440.0, 0.18, 0.18, 0.07);
      tone("sine", 587.33, 880.0, 0.24, 0.20, 0.14);
    } else if (kind === "rollover") {
      // Crisp bright arcade chime scaling with combo
      const f = D_MINOR_PENT[idx];
      tone("sine", f * 1.5, f * 1.52, 0.12, 0.20);
      tone("triangle", f * 3, f * 3.04, 0.09, 0.10, 0.015, 3600);
    } else if (kind === "spinner") {
      // Snappy electronic whir/tick
      const f = 520 + idx * 95;
      tone("triangle", f, f * 1.45, 0.045, 0.16, 0, 2800);
    } else if (kind === "lightshift") {
      // Shimmering upward 3-note space sweep
      const notes = [440.0, 587.33, 880.0];
      for (let i = 0; i < notes.length; i++) {
        tone("triangle", notes[i], notes[i] * 1.06, 0.16, 0.14, i * 0.05, 3000);
        tone("sine", notes[i] * 2, notes[i] * 2.02, 0.13, 0.08, i * 0.05 + 0.01);
      }
    } else if (kind === "lightshow") {
      // Celebratory Space Cadet-style rising arpeggio fanfare
      const fanfare = [587.33, 698.46, 880.0, 1046.5, 1174.66, 1396.91, 1760.0];
      for (let i = 0; i < fanfare.length; i++) {
        const f = fanfare[i];
        tone("sawtooth", f, f * 1.01, 0.22, 0.13, i * 0.048, 3600);
        tone("triangle", f * 0.5, f * 0.5, 0.24, 0.14, i * 0.048);
        if (i === fanfare.length - 1) {
          tone("sine", f, f * 1.005, 0.42, 0.18, i * 0.048 + 0.02);
        }
      }
    }
  }

  return {
    setEnabled(next) {
      enabled = Boolean(next);
      if (enabled) {
        ensureContext();
        if (playing) startArp();
      } else {
        stopArp();
      }
    },
    setPlaying(next) {
      playing = Boolean(next);
      if (enabled && playing) {
        startArp();
      } else {
        stopArp();
      }
    },
    play
  };
}
