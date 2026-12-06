// Registers <mascot-avatar>, mounts the Elm homepage app, and bridges browser ports.
(function () {
  "use strict";

  function prefersReducedMotion() {
    return Boolean(
      window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches
    );
  }

  function isSafeImageUrl(raw) {
    if (typeof raw !== "string") return false;
    var url = raw.trim();
    if (!url || url.indexOf("//") === 0) return false;
    if (/^https?:\/\//i.test(url) || url.charAt(0) === "/") return true;
    return url.indexOf(":") === -1;
  }

  function sanitizeSvgTree(svgEl) {
    var nodes = [svgEl].concat(Array.prototype.slice.call(svgEl.querySelectorAll("*")));
    for (var i = 0; i < nodes.length; i++) {
      var el = nodes[i];
      var tag = (el.tagName || "").toLowerCase();
      if (tag === "script" || tag === "foreignobject") {
        if (el.parentNode) el.parentNode.removeChild(el);
        continue;
      }
      var attrs = Array.prototype.slice.call(el.attributes || []);
      for (var j = 0; j < attrs.length; j++) {
        var name = attrs[j].name;
        var val = (attrs[j].value || "").trim();
        if (/^on/i.test(name)) {
          el.removeAttribute(name);
        } else if (/^(xlink:)?href$/i.test(name) && /^(javascript|data|vbscript):/i.test(val)) {
          el.removeAttribute(name);
        }
      }
    }
  }

  function getViewBox(svgEl, rect) {
    var vb = svgEl.viewBox && svgEl.viewBox.baseVal;
    if (vb && vb.width > 0 && vb.height > 0) {
      return { x: vb.x, y: vb.y, width: vb.width, height: vb.height };
    }
    var raw = svgEl.getAttribute("viewBox");
    if (raw) {
      var parts = raw.trim().split(/[\s,]+/).map(parseFloat);
      if (parts.length === 4 && parts.every(Number.isFinite) && parts[2] > 0 && parts[3] > 0) {
        return { x: parts[0], y: parts[1], width: parts[2], height: parts[3] };
      }
    }
    return {
      x: 0,
      y: 0,
      width: (rect && rect.width) || 100,
      height: (rect && rect.height) || 100
    };
  }

  function resolveElementCenter(el, svgEl) {
    var attrCx = parseFloat(el.getAttribute("data-eye-cx"));
    var attrCy = parseFloat(el.getAttribute("data-eye-cy"));
    if (Number.isFinite(attrCx) && Number.isFinite(attrCy)) {
      return { cx: attrCx, cy: attrCy, exact: true };
    }
    if (typeof el.getBBox === "function") {
      try {
        var box = el.getBBox();
        if (box && (box.width > 0 || box.height > 0)) {
          return {
            cx: box.x + box.width / 2,
            cy: box.y + box.height / 2,
            exact: true
          };
        }
      } catch (_) {}
    }
    var vb = getViewBox(svgEl);
    return { cx: vb.x + vb.width / 2, cy: vb.y + vb.height / 2, exact: false };
  }

  var trackedAvatars = new Set();
  var pointerBound = false;

  function onPointerMove(e) {
    if (e.pointerType === "touch" || prefersReducedMotion()) return;
    trackedAvatars.forEach(function (avatar) {
      avatar._trackPointer(e.clientX, e.clientY);
    });
  }

  function registerPointerTracking(avatar) {
    if (prefersReducedMotion()) return;
    trackedAvatars.add(avatar);
    if (!pointerBound && trackedAvatars.size > 0) {
      window.addEventListener("pointermove", onPointerMove, { passive: true });
      pointerBound = true;
    }
  }

  function unregisterPointerTracking(avatar) {
    trackedAvatars.delete(avatar);
    if (pointerBound && trackedAvatars.size === 0) {
      window.removeEventListener("pointermove", onPointerMove);
      pointerBound = false;
    }
  }

  if (window.customElements && !window.customElements.get("mascot-avatar")) {
    class MascotAvatar extends HTMLElement {
      static get observedAttributes() {
        return ["src", "alt"];
      }

      constructor() {
        super();
        this._svgMarkup = "";
        this._renderedKey = null;
        this._mode = "empty";
        this._svg = null;
        this._pupils = [];
        this._eyes = [];
        this._hasBlinkEyes = false;
        this._btn = null;
        this._clickTarget = null;
        this._blinkTimer = null;
        this._blinkEndTimer = null;
        this._winkTimer = null;
        this._onClick = this._handleClick.bind(this);
      }

      get svgMarkup() {
        return this._svgMarkup;
      }

      set svgMarkup(val) {
        var next = typeof val === "string" ? val : "";
        if (next === this._svgMarkup && this._mode === "svg") return;
        this._svgMarkup = next;
        if (this.isConnected) {
          this._render();
          this._bindInteractions();
        }
      }

      connectedCallback() {
        this._render();
        this._bindInteractions();
      }

      disconnectedCallback() {
        this._unbindInteractions();
      }

      attributeChangedCallback(name, oldVal, newVal) {
        if (oldVal === newVal || !this.isConnected) return;
        if (this._svgMarkup) return;
        this._render();
        this._bindInteractions();
      }

      _clearDom() {
        while (this.firstChild) {
          this.removeChild(this.firstChild);
        }
      }

      _render() {
        var markup = (this._svgMarkup || "").trim();
        if (markup) {
          var key = "svg:" + markup;
          if (this._renderedKey === key && this._svg && this._svg.parentNode === this) {
            return;
          }
          this._unbindInteractions();
          this._clearDom();
          this._svg = null;
          this._pupils = [];
          this._eyes = [];
          this._hasBlinkEyes = false;
          this._mode = "empty";
          this._renderedKey = null;

          var parser = new DOMParser();
          var doc = parser.parseFromString(markup, "image/svg+xml");
          if (!doc || doc.querySelector("parsererror")) return;
          var root = doc.documentElement;
          if (!root || (root.tagName || "").toLowerCase() !== "svg") return;

          var svgEl = document.importNode(root, true);
          sanitizeSvgTree(svgEl);
          svgEl.setAttribute("aria-hidden", "true");
          this.appendChild(svgEl);

          this._svg = svgEl;
          this._mode = "svg";
          this._renderedKey = key;

          var self = this;
          var eyeNodes = svgEl.querySelectorAll("[data-eye], [data-wink]");
          this._hasBlinkEyes = Boolean(svgEl.querySelector("[data-eye]"));
          this._eyes = Array.prototype.map.call(eyeNodes, function (el) {
            var center = resolveElementCenter(el, svgEl);
            el.style.transformOrigin = center.cx + "px " + center.cy + "px";
            return { el: el, cx: center.cx, cy: center.cy, exact: center.exact };
          });

          var pupilNodes = svgEl.querySelectorAll("[data-pupil]");
          this._pupils = Array.prototype.map.call(pupilNodes, function (el) {
            var center = resolveElementCenter(el, svgEl);
            var parsedMax = parseFloat(el.getAttribute("data-pupil-max"));
            return {
              el: el,
              cx: center.cx,
              cy: center.cy,
              exact: center.exact,
              maxOffset: Number.isFinite(parsedMax) ? parsedMax : 10
            };
          });
          return;
        }

        var src = (this.getAttribute("src") || "").trim();
        var alt = this.getAttribute("alt") || "";
        if (src && isSafeImageUrl(src)) {
          var imgKey = "img:" + src + "\u0000" + alt;
          if (this._renderedKey === imgKey && this._mode === "img") return;
          this._unbindInteractions();
          this._clearDom();
          this._svg = null;
          this._pupils = [];
          this._eyes = [];
          this._hasBlinkEyes = false;

          var img = document.createElement("img");
          img.className = "mascot-img";
          img.setAttribute("src", src);
          img.setAttribute("alt", alt);
          this.appendChild(img);

          this._mode = "img";
          this._renderedKey = imgKey;
          return;
        }

        this._unbindInteractions();
        this._clearDom();
        this._svg = null;
        this._pupils = [];
        this._eyes = [];
        this._hasBlinkEyes = false;
        this._mode = "empty";
        this._renderedKey = null;
      }

      _ensureEyeOrigins() {
        if (!this._svg) return;
        for (var i = 0; i < this._eyes.length; i++) {
          var eye = this._eyes[i];
          if (!eye.exact) {
            var center = resolveElementCenter(eye.el, this._svg);
            eye.cx = center.cx;
            eye.cy = center.cy;
            eye.exact = center.exact;
            eye.el.style.transformOrigin = center.cx + "px " + center.cy + "px";
          }
        }
      }

      _bindInteractions() {
        this._unbindInteractions();
        if (!this.isConnected || this._mode !== "svg") return;

        this._btn = this.closest ? this.closest(".mascot-btn") : null;
        this._clickTarget = this._btn || this;
        this._clickTarget.addEventListener("click", this._onClick);

        if (this._pupils.length > 0) {
          registerPointerTracking(this);
        }
        this._scheduleBlink();
      }

      _unbindInteractions() {
        unregisterPointerTracking(this);
        if (this._clickTarget) {
          this._clickTarget.removeEventListener("click", this._onClick);
          this._clickTarget = null;
        }
        clearTimeout(this._blinkTimer);
        clearTimeout(this._blinkEndTimer);
        clearTimeout(this._winkTimer);
        this._blinkTimer = null;
        this._blinkEndTimer = null;
        this._winkTimer = null;
        this.classList.remove("is-blinking", "is-winking");
        if (this._btn) {
          this._btn.classList.remove("is-blinking", "is-winking");
          this._btn = null;
        }
      }

      _toggleClass(name, enabled) {
        this.classList.toggle(name, enabled);
        if (this._btn) this._btn.classList.toggle(name, enabled);
      }

      _scheduleBlink() {
        if (!this.isConnected || this._mode !== "svg" || !this._hasBlinkEyes || prefersReducedMotion()) {
          return;
        }
        var self = this;
        var delay = 4200 + Math.random() * 2400;
        clearTimeout(this._blinkTimer);
        this._blinkTimer = setTimeout(function () {
          if (!self.isConnected || prefersReducedMotion()) return;
          self._ensureEyeOrigins();
          self._toggleClass("is-blinking", true);
          clearTimeout(self._blinkEndTimer);
          self._blinkEndTimer = setTimeout(function () {
            self._toggleClass("is-blinking", false);
            self._scheduleBlink();
          }, 140);
        }, delay);
      }

      _handleClick() {
        if (this._mode !== "svg" || prefersReducedMotion()) return;
        var self = this;
        this._ensureEyeOrigins();
        this._toggleClass("is-winking", true);
        clearTimeout(this._winkTimer);
        this._winkTimer = setTimeout(function () {
          self._toggleClass("is-winking", false);
        }, 320);
      }

      _trackPointer(clientX, clientY) {
        if (!this._svg || !this._pupils.length) return;
        var rect = this._svg.getBoundingClientRect();
        if (!rect.width || !rect.height) return;
        var vb = getViewBox(this._svg, rect);
        var scaleX = vb.width / rect.width;
        var scaleY = vb.height / rect.height;

        for (var i = 0; i < this._pupils.length; i++) {
          var p = this._pupils[i];
          if (!p.exact) {
            var center = resolveElementCenter(p.el, this._svg);
            p.cx = center.cx;
            p.cy = center.cy;
            p.exact = center.exact;
          }
          var eyeX = rect.left + (p.cx - vb.x) / scaleX;
          var eyeY = rect.top + (p.cy - vb.y) / scaleY;
          var dx = clientX - eyeX;
          var dy = clientY - eyeY;
          var dist = Math.hypot(dx, dy);
          var pull = Math.min(1, dist / 240);
          var tx = dist ? (dx / dist) * p.maxOffset * pull : 0;
          var ty = dist ? (dy / dist) * p.maxOffset * pull : 0;
          p.el.setAttribute("transform", "translate(" + tx.toFixed(2) + " " + ty.toFixed(2) + ")");
        }
      }
    }

    window.customElements.define("mascot-avatar", MascotAvatar);
  }

  if (!window.Elm || !window.Elm.Main) return;

  var reducedMotion = prefersReducedMotion();
  var BOOT_COOKIE = "calculon_booted";

  function hasBootCookie() {
    try {
      return new RegExp("(?:^|;\\s*)" + BOOT_COOKIE + "=1(?:;|$)").test(document.cookie || "");
    } catch (_) {
      return false;
    }
  }

  function setBootCookie() {
    try {
      var attrs = BOOT_COOKIE + "=1; path=/; SameSite=Lax";
      if (window.location && window.location.protocol === "https:") {
        attrs += "; Secure";
      }
      document.cookie = attrs;
    } catch (_) {}
  }

  var skipBoot = reducedMotion || hasBootCookie();
  if (!hasBootCookie()) {
    setBootCookie();
  }

  var siteConfig = window.__SITE_CONFIG__ || null;
  var promptUser =
    (siteConfig &&
      siteConfig.site &&
      typeof siteConfig.site.promptUser === "string" &&
      siteConfig.site.promptUser.trim()) ||
    "guest";

  function buildVisitorInfo(user) {
    var ua = (navigator && navigator.userAgent) || "";
    var platform = (navigator && navigator.userAgentData && navigator.userAgentData.platform) || "";
    var device = "";

    if (/iPhone/i.test(ua)) {
      device = "iPhone";
    } else if (/iPad/i.test(ua)) {
      device = "iPad";
    } else if (/Android/i.test(ua) || /Android/i.test(platform)) {
      device = "Android";
    } else if (/CrOS/i.test(ua) || /Chrome OS/i.test(platform)) {
      device = "Chromebook";
    } else if (/Macintosh|Mac OS X/i.test(ua) || /macOS|Mac/i.test(platform)) {
      device = "Mac";
    } else if (/Windows/i.test(ua) || /Windows/i.test(platform)) {
      device = "Windows";
    } else if (/Linux/i.test(ua) || /Linux/i.test(platform)) {
      device = "Linux";
    }

    var browser = "";
    if (/Edg\//i.test(ua)) {
      browser = "Edge";
    } else if (/Firefox\//i.test(ua) || /FxiOS\//i.test(ua)) {
      browser = "Firefox";
    } else if (/Chrome\//i.test(ua) || /CriOS\//i.test(ua)) {
      browser = "Chrome";
    } else if (/Safari\//i.test(ua)) {
      browser = "Safari";
    }

    var parts = [];
    if (device) parts.push(device);
    if (browser) parts.push(browser);
    return parts.length ? user + " \u2014 " + parts.join(" \u00b7 ") : user;
  }

  var app = window.Elm.Main.init({
    flags: {
      config: siteConfig,
      siteOrigin: (window.location && window.location.origin) || "",
      reducedMotion: reducedMotion,
      skipBoot: skipBoot,
      visitorInfo: buildVisitorInfo(promptUser)
    }
  });
  var copyTimers = {};

  function copyToClipboard(text, onDone) {
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(onDone, function () {});
    }
  }

  function focusPromptInput(scroll) {
    var input = document.getElementById("term-input");
    var promptRow = document.getElementById("term-prompt-row");
    if (!input || (promptRow && promptRow.hidden)) return false;
    var wasFocused = document.activeElement === input;
    input.focus({ preventScroll: true });
    if (!wasFocused && input.value && typeof input.setSelectionRange === "function") {
      var len = input.value.length;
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
      var viewport = document.getElementById("term-viewport");
      var promptRow = document.getElementById("term-prompt-row");
      var input = document.getElementById("term-input");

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
      } else if (intent.kind === "startPinball") {
        var stage = document.getElementById("pinball-stage");
        if (stage && typeof stage.startPinball === "function") {
          stage.startPinball();
        }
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
    var input = document.getElementById("term-input");
    if (input && document.activeElement === input) return;
    var t = e.target;
    if (t && (t === input || t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return;
    if (t && t.closest && t.closest("input, textarea, select, [contenteditable]")) return;

    var active = document.activeElement;
    var onInteractive = Boolean(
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
})();
