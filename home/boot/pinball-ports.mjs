// Thin JS port shim for Elm pinball: DOM word-rect scanning, persistence, audio, and mascot wink.
import { createPinballAudio } from "./pinball-audio.mjs";

function loadStorage(key, fallback) {
  try {
    const v = window.localStorage.getItem(key);
    return v === null ? fallback : v;
  } catch (_) {
    return fallback;
  }
}

export function readPinballFlags() {
  const rawHigh = parseInt(loadStorage("calculon_pinball_highscore", "0"), 10);
  let nudged = false;
  try {
    nudged = /(?:^|;\s*)calculon_pb_nudged=1(?:;|$)/.test(document.cookie || "");
  } catch (_) {}
  return {
    width: window.innerWidth || 1280,
    height: window.innerHeight || 800,
    highScore: Number.isFinite(rawHigh) && rawHigh > 0 ? rawHigh : 0,
    username: loadStorage("calculon_pinball_username", ""),
    submitOptIn: loadStorage("calculon_pinball_submit_opt", "false") === "true",
    nudged: nudged
  };
}

// Light / muted / secondary text passes through so the ball doesn't hit a solid wall.
const PASSTHROUGH_SELECTOR = [
  ".prompt-ps1", ".term-prompt", ".prompt-user", ".prompt-host", ".prompt-dim", ".prompt-dir", ".prompt-sigil",
  ".term-muted", ".hero-intro", ".contact-lead", ".card-desc", ".card-repo", ".card-foot",
  ".repo-stats", ".lang-legend", ".browse-link", ".sep", ".term-prompt-row"
].join(",");

function scanTargets(bounds) {
  const root = document.getElementById("term-session");
  if (!root || !bounds) return { targets: [], mascotBumper: null };
  const minY = bounds.tableTop + 6;
  const maxY = typeof bounds.maxY === "number" ? bounds.maxY : bounds.tableBottom - 175;
  const targets = [];
  let mascotBumper = null;

  const mascot = root.querySelector("mascot-avatar");
  if (mascot) {
    const mr = mascot.getBoundingClientRect();
    if (mr.width > 10 && mr.bottom > minY && mr.top < maxY) {
      mascotBumper = { x: mr.left + mr.width / 2, y: mr.top + mr.height / 2, r: Math.min(mr.width, mr.height) * 0.46 };
    }
  }

  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null, false);
  const range = document.createRange();
  let node;
  while ((node = walker.nextNode()) && targets.length < 320) {
    const text = node.nodeValue;
    if (!text || !/\S/.test(text)) continue;
    const parent = node.parentElement;
    if (!parent || parent.offsetParent === null) continue;
    if (parent.closest && parent.closest(PASSTHROUGH_SELECTOR)) continue;
    const pr = parent.getBoundingClientRect();
    if (pr.width < 2 || pr.height < 2 || pr.bottom < minY || pr.top > maxY) continue;
    const re = /\S+/g;
    let m;
    while ((m = re.exec(text)) !== null && targets.length < 320) {
      try {
        range.setStart(node, m.index);
        range.setEnd(node, m.index + m[0].length);
        const r = range.getBoundingClientRect();
        if (r.width >= 3 && r.height >= 5 && r.bottom >= minY && r.top <= maxY && r.left >= bounds.tableLeft && r.right <= bounds.tableRight) {
          targets.push({ x: r.left - 1, y: r.top - 1, w: r.width + 2, h: r.height + 2, word: m[0] });
        }
      } catch (_) {}
    }
  }
  return { targets, mascotBumper };
}

export function createPinballBridge(app) {
  const audio = createPinballAudio();
  let lastBounds = null;
  let playing = false;
  let scanTimer = 0;

  function emitScan(bounds) {
    lastBounds = bounds || lastBounds;
    if (!lastBounds || !app.ports || !app.ports.pinballTargetsScanned) return;
    app.ports.pinballTargetsScanned.send(scanTargets(lastBounds));
  }

  function scheduleScan() {
    if (!playing || !lastBounds) return;
    clearTimeout(scanTimer);
    scanTimer = setTimeout(function () { if (playing) emitScan(lastBounds); }, 90);
  }

  window.addEventListener("scroll", scheduleScan, { capture: true, passive: true });
  window.addEventListener("keydown", function (e) {
    if (!window.__PINBALL_ACTIVE__) return;
    const t = e.target;
    if (t && (t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return;
    if (e.code === "Space" || e.code === "ArrowLeft" || e.code === "ArrowRight" || e.code === "ArrowDown") e.preventDefault();
  }, { passive: false });

  return function handlePinballIntent(intent) {
    if (intent.kind === "pinballScan") {
      emitScan(intent);
    } else if (intent.kind === "pinballStorage") {
      try { window.localStorage.setItem(intent.key, String(intent.value)); } catch (_) {}
    } else if (intent.kind === "pinballNudgeCookie") {
      try { document.cookie = "calculon_pb_nudged=1; Path=/; Max-Age=31536000; SameSite=Lax"; } catch (_) {}
    } else if (intent.kind === "pinballDomState") {
      playing = Boolean(intent.playing);
      window.__PINBALL_ACTIVE__ = Boolean(intent.active);
      if (document.documentElement) {
        if (intent.active) document.documentElement.setAttribute("data-pinball-active", "true");
        else document.documentElement.removeAttribute("data-pinball-active");
        if (playing) document.documentElement.setAttribute("data-pinball-playing", "true");
        else document.documentElement.removeAttribute("data-pinball-playing");
      }
    } else if (intent.kind === "pinballWinkMascot") {
      const m = document.querySelector("#term-session mascot-avatar");
      if (m && typeof m._triggerWink === "function") m._triggerWink();
    } else if (intent.kind === "pinballSound") {
      audio.play(intent.sfx, intent.combo || 1);
    } else if (intent.kind === "pinballAudioState") {
      audio.setEnabled(Boolean(intent.enabled));
      audio.setPlaying(Boolean(intent.playing));
    }
  };
}
