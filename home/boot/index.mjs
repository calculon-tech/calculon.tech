// Registers <mascot-avatar>, mounts the Elm homepage app, and bridges browser ports.
import { prefersReducedMotion, registerMascotAvatar } from "./mascot.mjs";
import { createPinballBridge, readPinballFlags } from "./pinball-ports.mjs";
import { buildVisitorInfo, copyToClipboard } from "./visitor.mjs";

const BOOT_COOKIE = "calculon_booted";

function hasBootCookie() {
  try {
    return new RegExp("(?:^|;\\s*)" + BOOT_COOKIE + "=1(?:;|$)").test(document.cookie || "");
  } catch (_) {
    return false;
  }
}

function setBootCookie() {
  try {
    let attrs = BOOT_COOKIE + "=1; path=/; SameSite=Lax";
    if (window.location && window.location.protocol === "https:") {
      attrs += "; Secure";
    }
    document.cookie = attrs;
  } catch (_) {}
}

function boot() {
  registerMascotAvatar();

  if (!window.Elm || !window.Elm.Main) return;

  const reducedMotion = prefersReducedMotion();
  const skipBoot = reducedMotion || hasBootCookie();
  if (!hasBootCookie()) {
    setBootCookie();
  }

  const siteConfig = window.__SITE_CONFIG__ || null;
  const promptUser =
    (siteConfig &&
      siteConfig.site &&
      typeof siteConfig.site.promptUser === "string" &&
      siteConfig.site.promptUser.trim()) ||
    "guest";

  const app = window.Elm.Main.init({
    flags: {
      config: siteConfig,
      siteOrigin: (window.location && window.location.origin) || "",
      reducedMotion: reducedMotion,
      skipBoot: skipBoot,
      visitorInfo: buildVisitorInfo(promptUser),
      pinball: readPinballFlags()
    }
  });
  const handlePinballIntent = createPinballBridge(app);
  const copyTimers = {};

  function focusPromptInput(scroll) {
    const input = document.getElementById("term-input");
    const promptRow = document.getElementById("term-prompt-row");
    if (!input || (promptRow && promptRow.hidden)) return false;
    const wasFocused = document.activeElement === input;
    input.focus({ preventScroll: true });
    if (!wasFocused && input.value && typeof input.setSelectionRange === "function") {
      const len = input.value.length;
      input.setSelectionRange(len, len);
    }
    if (scroll && promptRow && promptRow.scrollIntoView) {
      promptRow.scrollIntoView({ behavior: reducedMotion ? "auto" : "smooth", block: "nearest" });
    }
    return true;
  }

  if (app.ports && app.ports.sendIntent) {
    app.ports.sendIntent.subscribe(function (intent) {
      if (!intent || !intent.kind) return;
      const viewport = document.getElementById("term-viewport");
      const promptRow = document.getElementById("term-prompt-row");
      const input = document.getElementById("term-input");

      if (intent.kind === "copy") {
        copyToClipboard(intent.text || "", function () {
          clearTimeout(copyTimers[intent.key]);
          copyTimers[intent.key] = setTimeout(function () {
            if (app.ports.shortcutPressed) app.ports.shortcutPressed.send("clearCopy:" + intent.key);
          }, 1800);
        });
      } else if (intent.kind === "openUrl" && intent.url) {
        if (/^mailto:/.test(intent.url)) {
          window.location.href = intent.url;
        } else {
          window.open(intent.url, "_blank", "noopener,noreferrer");
        }
      } else if (intent.kind === "focusInput") {
        // Retry on the next frame when interrupting boot mounts #term-input asynchronously.
        if (!focusPromptInput(Boolean(intent.scroll))) {
          window.requestAnimationFrame(function () {
            focusPromptInput(Boolean(intent.scroll));
          });
        }
      } else if (intent.kind === "blurInput" && input) {
        input.blur();
      } else if (intent.kind === "scrollBottom") {
        window.requestAnimationFrame(function () {
          if (promptRow && promptRow.scrollIntoView) promptRow.scrollIntoView({ behavior: "auto", block: "end" });
          if (viewport) viewport.scrollTop = viewport.scrollHeight;
        });
      } else if (intent.kind === "scrollTop") {
        window.requestAnimationFrame(function () {
          if (viewport) viewport.scrollTop = 0;
        });
      } else {
        handlePinballIntent(intent);
      }
    });
  }

  document.addEventListener("keydown", function (e) {
    if (window.__PINBALL_ACTIVE__) return;
    if (e.ctrlKey && !e.metaKey && !e.altKey && e.key.toLowerCase() === "l") {
      e.preventDefault();
      if (app.ports && app.ports.shortcutPressed) app.ports.shortcutPressed.send("clear");
      return;
    }
    if (e.ctrlKey || e.metaKey || e.altKey || e.isComposing) return;
    const input = document.getElementById("term-input");
    if (input && document.activeElement === input) return;
    const t = e.target;
    if (t && (t === input || t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return;
    if (t && t.closest && t.closest("input, textarea, select, [contenteditable]")) return;

    const active = document.activeElement;
    const onInteractive = Boolean(
      (active && active.closest && active.closest("a, button")) ||
      (t && t.closest && t.closest("a, button"))
    );

    if (e.key && e.key.length === 1) {
      // Keep Space working on focused links/buttons and for scrolling when input is empty.
      if (e.key === " " && (onInteractive || !input || input.value === "")) return;
      e.preventDefault();
      focusPromptInput(true);
      if (app.ports && app.ports.typeChar) app.ports.typeChar.send(e.key);
      return;
    }

    if (e.key === "Enter" && !onInteractive) {
      e.preventDefault();
      if (app.ports && app.ports.shortcutPressed) app.ports.shortcutPressed.send("focus");
      return;
    }

    if (e.key === "Backspace" && input && input.value.length > 0) {
      focusPromptInput(true);
    }
  });

  // Load Listmonk's Turnstile signup handler once Elm mounts the newsletter form.
  (function mountSiteSignup() {
    let loaded = false;
    function attach() {
      if (loaded || !document.querySelector("form[data-site-signup]")) return false;
      loaded = true;
      const script = document.createElement("script");
      script.src = "https://gossipgirl.calculon.tech/site-signup.js";
      document.head.appendChild(script);
      return true;
    }
    if (!attach() && typeof MutationObserver === "function") {
      const obs = new MutationObserver(function () {
        if (attach()) obs.disconnect();
      });
      obs.observe(document.body, { childList: true, subtree: true });
    }
  })();
}

boot();
