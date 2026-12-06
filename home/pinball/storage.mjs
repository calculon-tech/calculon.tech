// Storage, nudge cookie, API URL, math, and formatting helpers for pinball.

export const MIN_DESKTOP_WIDTH = 1100;
export const SHRINK_SCALE = 0.72;
export const HIGH_SCORE_KEY = "calculon_pinball_highscore";
export const USERNAME_KEY = "calculon_pinball_username";
export const SUBMIT_OPT_KEY = "calculon_pinball_submit_opt";
export const NUDGE_COOKIE = "calculon_pb_nudged";

export function hasNudgeCookie() {
  try {
    return /(?:^|;\s*)calculon_pb_nudged=1(?:;|$)/.test(document.cookie || "");
  } catch (_) {
    return false;
  }
}

export function setNudgeCookie() {
  try {
    document.cookie = NUDGE_COOKIE + "=1; Path=/; Max-Age=31536000; SameSite=Lax";
  } catch (_) {}
}

export function prefersReducedMotion() {
  return Boolean(
    window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches
  );
}

export function clamp(v, lo, hi) {
  return v < lo ? lo : v > hi ? hi : v;
}

export function lerp(a, b, t) {
  return a + (b - a) * t;
}

export function easeOutCubic(t) {
  const u = 1 - clamp(t, 0, 1);
  return 1 - u * u * u;
}

export function padStart(str, len) {
  let s = String(str);
  while (s.length < len) s = " " + s;
  return s;
}

export function padEnd(str, len) {
  let s = String(str);
  while (s.length < len) s = s + " ";
  return s;
}

export function formatTime(date) {
  const h = String(date.getHours()).padStart(2, "0");
  const m = String(date.getMinutes()).padStart(2, "0");
  const s = String(date.getSeconds()).padStart(2, "0");
  return h + ":" + m + ":" + s;
}

export function formatScore(n) {
  return String(Math.max(0, Math.floor(n))).padStart(6, "0");
}

export function scoresApiUrl() {
  const host = (window.location && window.location.hostname) || "";
  if (/\.pages\.dev$/i.test(host)) {
    return "https://calculon.tech/home/api/scores";
  }
  return "/home/api/scores";
}

export function loadStorage(key, fallback) {
  try {
    const v = window.localStorage.getItem(key);
    return v === null ? fallback : v;
  } catch (_) {
    return fallback;
  }
}

export function saveStorage(key, val) {
  try {
    window.localStorage.setItem(key, String(val));
  } catch (_) {}
}

export function loadHighScore() {
  const parsed = parseInt(loadStorage(HIGH_SCORE_KEY, "0"), 10);
  return Number.isFinite(parsed) && parsed > 0 ? parsed : 0;
}
