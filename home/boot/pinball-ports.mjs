// Thin JS port shim for Elm pinball: DOM word-rect scanning, persistence, audio, and mascot wink.
import { createPinballAudio } from "./pinball-audio.mjs";
import { createPinballPasskey, isPasskeySupported } from "./pinball-passkey.mjs";
import { setMascotBallTarget, clearMascotBallTarget } from "./mascot.mjs";

const SAVED_GAME_KEY = "calculon_pinball_saved_game";
const SESSION_ID_KEY = "calculon_pinball_session_id";
const TURNSTILE_SCRIPT_URL = "https://challenges.cloudflare.com/turnstile/v0/api.js?render=explicit";
const TURNSTILE_TIMEOUT_MS = 45000;

let turnstileLoadPromise = null;

function loadTurnstileApi() {
  if (window.turnstile && typeof window.turnstile.render === "function") {
    return Promise.resolve(window.turnstile);
  }
  if (turnstileLoadPromise) {
    return turnstileLoadPromise;
  }
  turnstileLoadPromise = new Promise(function (resolve, reject) {
    const existing = document.querySelector('script[data-pb-turnstile="true"]');
    const script = existing || document.createElement("script");
    function onLoad() {
      if (window.turnstile && typeof window.turnstile.render === "function") {
        resolve(window.turnstile);
      } else {
        turnstileLoadPromise = null;
        reject(new Error("Turnstile API unavailable"));
      }
    }
    function onError() {
      turnstileLoadPromise = null;
      if (script.parentNode) script.parentNode.removeChild(script);
      reject(new Error("Failed to load Turnstile"));
    }
    script.addEventListener("load", onLoad, { once: true });
    script.addEventListener("error", onError, { once: true });
    if (!existing) {
      script.src = TURNSTILE_SCRIPT_URL;
      script.async = true;
      script.defer = true;
      script.setAttribute("data-pb-turnstile", "true");
      (document.head || document.documentElement).appendChild(script);
    }
  });
  return turnstileLoadPromise;
}

function ensureTurnstileOverlay() {
  let overlay = document.getElementById("pb-turnstile-overlay");
  if (!overlay) {
    overlay = document.createElement("div");
    overlay.id = "pb-turnstile-overlay";
    overlay.className = "pb-turnstile-overlay";
    overlay.hidden = true;

    const card = document.createElement("div");
    card.className = "pb-turnstile-card";
    card.setAttribute("role", "dialog");
    card.setAttribute("aria-label", "Verify score submission");

    const hdr = document.createElement("div");
    hdr.className = "pb-turnstile-hdr";

    const title = document.createElement("span");
    title.className = "pb-turnstile-title";
    title.textContent = "VERIFY SCORE";

    const closeBtn = document.createElement("button");
    closeBtn.type = "button";
    closeBtn.className = "pb-turnstile-close";
    closeBtn.setAttribute("aria-label", "Cancel verification");
    closeBtn.textContent = "\u00d7";

    hdr.appendChild(title);
    hdr.appendChild(closeBtn);

    const widgetEl = document.createElement("div");
    widgetEl.className = "pb-turnstile-widget";

    card.appendChild(hdr);
    card.appendChild(widgetEl);
    overlay.appendChild(card);
    document.body.appendChild(overlay);
  }
  return {
    overlay: overlay,
    closeBtn: overlay.querySelector(".pb-turnstile-close"),
    widgetEl: overlay.querySelector(".pb-turnstile-widget")
  };
}

function loadStorage(key, fallback) {
  try {
    const v = window.localStorage.getItem(key);
    return v === null ? fallback : v;
  } catch (_) {
    return fallback;
  }
}

function readSavedGame() {
  const raw = loadStorage(SAVED_GAME_KEY, "");
  if (!raw) return null;
  try {
    const d = JSON.parse(raw);
    if (!d || typeof d !== "object") return null;
    const score = Number.isInteger(d.score) && d.score >= 0 ? d.score : null;
    const balls = Number.isInteger(d.balls) && d.balls >= 1 ? d.balls : null;
    const combo = Number.isInteger(d.combo) && d.combo >= 1 ? d.combo : null;
    const hits = Number.isInteger(d.hits) && d.hits >= 0 ? d.hits : null;
    const playSeconds = typeof d.playSeconds === "number" && Number.isFinite(d.playSeconds) && d.playSeconds >= 0 ? d.playSeconds : null;
    const ballStateKind = typeof d.ballStateKind === "string" ? d.ballStateKind : null;
    const rx = typeof d.rx === "number" && Number.isFinite(d.rx) ? d.rx : null;
    const ry = typeof d.ry === "number" && Number.isFinite(d.ry) ? d.ry : null;
    const vx = typeof d.vx === "number" && Number.isFinite(d.vx) ? d.vx : null;
    const vy = typeof d.vy === "number" && Number.isFinite(d.vy) ? d.vy : null;
    if (
      score === null || balls === null || combo === null || hits === null ||
      playSeconds === null || ballStateKind === null ||
      rx === null || ry === null || vx === null || vy === null
    ) {
      return null;
    }
    const hitLog = Array.isArray(d.hitLog)
      ? d.hitLog
          .filter((e) => e && typeof e.word === "string" && Number.isInteger(e.pts))
          .slice(0, 10)
          .map((e) => ({ word: e.word, pts: e.pts }))
      : [];
    return { score, balls, combo, hits, playSeconds, ballStateKind, rx, ry, vx, vy, hitLog };
  } catch (_) {
    return null;
  }
}

function loadOrCreateSessionId() {
  try {
    const existing = window.sessionStorage.getItem(SESSION_ID_KEY);
    if (existing && existing.length >= 8) return existing;
  } catch (_) {}
  let id = "";
  try {
    if (window.crypto && typeof window.crypto.randomUUID === "function") {
      id = window.crypto.randomUUID();
    } else if (window.crypto && typeof window.crypto.getRandomValues === "function") {
      const bytes = new Uint8Array(16);
      window.crypto.getRandomValues(bytes);
      id = Array.from(bytes, (b) => b.toString(16).padStart(2, "0")).join("");
    }
  } catch (_) {}
  if (!id) {
    id = Math.random().toString(16).slice(2) + Date.now().toString(16);
  }
  try {
    window.sessionStorage.setItem(SESSION_ID_KEY, id);
  } catch (_) {}
  return id;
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
    nudged: nudged,
    savedGame: readSavedGame(),
    sessionId: loadOrCreateSessionId(),
    passkeySupported: isPasskeySupported()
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
  const passkey = createPinballPasskey(app);
  let lastBounds = null;
  let playing = false;
  let scanTimer = 0;
  let domObserver = null;
  let activeTurnstileCancel = null;
  let presenceStream = null;
  let presenceUrl = "";
  let presenceSessionId = "";

  function emitTurnstileResult(payload) {
    if (!app.ports || !app.ports.pinballTurnstileToken) return;
    app.ports.pinballTurnstileToken.send(payload);
  }

  function requestTurnstileToken(siteKey) {
    if (activeTurnstileCancel) {
      activeTurnstileCancel(false);
    }
    const trimmedKey = typeof siteKey === "string" ? siteKey.trim() : "";
    if (!trimmedKey) {
      emitTurnstileResult({ ok: false, token: null, error: "Verification unavailable" });
      return;
    }

    const els = ensureTurnstileOverlay();
    const overlay = els.overlay;
    const closeBtn = els.closeBtn;
    const widgetEl = els.widgetEl;
    let settled = false;
    let widgetId = null;
    let timer = 0;

    function cleanup() {
      clearTimeout(timer);
      timer = 0;
      overlay.hidden = true;
      if (closeBtn) closeBtn.onclick = null;
      if (widgetId !== null && window.turnstile && typeof window.turnstile.remove === "function") {
        try { window.turnstile.remove(widgetId); } catch (_) {}
      }
      widgetId = null;
      if (widgetEl) widgetEl.innerHTML = "";
      if (activeTurnstileCancel === cancel) activeTurnstileCancel = null;
    }

    function finish(payload) {
      if (settled) return;
      settled = true;
      cleanup();
      emitTurnstileResult(payload);
    }

    function cancel(notify) {
      if (settled) return;
      settled = true;
      cleanup();
      if (notify) {
        emitTurnstileResult({ ok: false, token: null, error: "Verification cancelled" });
      }
    }

    activeTurnstileCancel = cancel;
    if (closeBtn) {
      closeBtn.onclick = function () {
        cancel(true);
      };
    }

    timer = setTimeout(function () {
      finish({ ok: false, token: null, error: "Verification timed out — try again" });
    }, TURNSTILE_TIMEOUT_MS);

    loadTurnstileApi()
      .then(function (turnstile) {
        if (settled) return;
        overlay.hidden = true;
        if (widgetEl) widgetEl.innerHTML = "";
        try {
          widgetId = turnstile.render(widgetEl, {
            sitekey: trimmedKey,
            size: "compact",
            theme: "auto",
            appearance: "interaction-only",
            execution: "execute",
            "before-interactive-callback": function () {
              if (!settled) overlay.hidden = false;
            },
            "after-interactive-callback": function () {
              overlay.hidden = true;
            },
            callback: function (token) {
              finish({ ok: true, token: token || null, error: null });
            },
            "error-callback": function () {
              finish({ ok: false, token: null, error: "Verification failed — try again" });
            },
            "expired-callback": function () {
              finish({ ok: false, token: null, error: "Verification expired — try again" });
            }
          });
          if (typeof turnstile.execute === "function") {
            turnstile.execute(widgetId);
          }
        } catch (_) {
          finish({ ok: false, token: null, error: "Verification failed — try again" });
        }
      })
      .catch(function () {
        finish({ ok: false, token: null, error: "Could not load verification — try again" });
      });
  }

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

  function syncDomObserver(active) {
    if (domObserver) {
      domObserver.disconnect();
      domObserver = null;
    }
    if (!active || typeof MutationObserver !== "function") return;
    const root = document.getElementById("term-session");
    if (!root) return;
    domObserver = new MutationObserver(function () {
      scheduleScan();
    });
    domObserver.observe(root, { childList: true, subtree: true });
  }

  function openPresenceStream(streamUrl) {
    if (presenceStream) {
      try { presenceStream.close(); } catch (_) {}
      presenceStream = null;
    }
    if (!streamUrl || typeof window.EventSource !== "function") return;
    try {
      const es = new window.EventSource(streamUrl);
      es.onmessage = function (e) {
        if (!app.ports || !app.ports.pinballLivePlayers) return;
        try {
          const d = JSON.parse(e.data);
          if (d && Number.isInteger(d.live) && d.live >= 0) {
            app.ports.pinballLivePlayers.send(d.live);
          }
        } catch (_) {}
      };
      presenceStream = es;
    } catch (_) {}
  }

  window.addEventListener("pagehide", function () {
    if (!playing || !presenceUrl || !presenceSessionId) return;
    const payload = JSON.stringify({ id: presenceSessionId, playing: false });
    try {
      if (navigator && typeof navigator.sendBeacon === "function") {
        const ok = navigator.sendBeacon(
          presenceUrl,
          new Blob([payload], { type: "application/json" })
        );
        if (ok) return;
      }
    } catch (_) {}
    try {
      if (typeof window.fetch === "function") {
        window.fetch(presenceUrl, {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: payload,
          keepalive: true
        });
      }
    } catch (_) {}
  });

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
      syncDomObserver(playing);
      if (document.documentElement) {
        if (intent.active) document.documentElement.setAttribute("data-pinball-active", "true");
        else document.documentElement.removeAttribute("data-pinball-active");
        if (playing) document.documentElement.setAttribute("data-pinball-playing", "true");
        else document.documentElement.removeAttribute("data-pinball-playing");
      }
      if (!playing || !intent.active) {
        clearMascotBallTarget();
        if (document.documentElement) {
          document.documentElement.removeAttribute("data-pb-light");
          document.documentElement.removeAttribute("data-pb-lightshow");
        }
      }
    } else if (intent.kind === "pinballBallPos") {
      if (intent.active && typeof intent.x === "number" && typeof intent.y === "number") {
        setMascotBallTarget(intent.x, intent.y);
      } else {
        clearMascotBallTarget();
      }
    } else if (intent.kind === "pinballBoardLight") {
      if (document.documentElement) {
        if (typeof intent.mode === "string" && intent.mode.length > 0) {
          document.documentElement.setAttribute("data-pb-light", String(intent.mode));
        } else {
          document.documentElement.removeAttribute("data-pb-light");
        }
        if (intent.show) document.documentElement.setAttribute("data-pb-lightshow", "true");
        else document.documentElement.removeAttribute("data-pb-lightshow");
      }
    } else if (intent.kind === "pinballWinkMascot") {
      const m = document.querySelector("#term-session mascot-avatar");
      if (m && typeof m._triggerWink === "function") m._triggerWink();
    } else if (intent.kind === "pinballSound") {
      audio.play(intent.sfx, intent.combo || 1);
    } else if (intent.kind === "pinballAudioState") {
      audio.setEnabled(Boolean(intent.enabled));
      audio.setPlaying(Boolean(intent.playing));
    } else if (intent.kind === "pinballSaveGame") {
      try { window.localStorage.setItem(SAVED_GAME_KEY, JSON.stringify(intent.data)); } catch (_) {}
    } else if (intent.kind === "pinballClearSave") {
      try { window.localStorage.removeItem(SAVED_GAME_KEY); } catch (_) {}
    } else if (intent.kind === "pinballTurnstileRequest") {
      requestTurnstileToken(intent.siteKey);
    } else if (intent.kind === "pinballPresenceStream") {
      presenceUrl = typeof intent.presenceUrl === "string" ? intent.presenceUrl : "";
      presenceSessionId = typeof intent.sessionId === "string" ? intent.sessionId : "";
      openPresenceStream(typeof intent.streamUrl === "string" ? intent.streamUrl : "");
    } else if (intent.kind === "pinballPasskeyRegister") {
      passkey.register(intent.name);
    } else if (intent.kind === "pinballPasskeyLogin") {
      passkey.login();
    } else if (intent.kind === "pinballPasskeyLogout") {
      passkey.logout();
    }
  };
}
