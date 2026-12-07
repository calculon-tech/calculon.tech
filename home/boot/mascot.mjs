// <mascot-avatar> custom element: SVG sanitization, pointer eye tracking, blink, and wink.

export function prefersReducedMotion() {
  return Boolean(
    window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches
  );
}

function isSafeImageUrl(raw) {
  if (typeof raw !== "string") return false;
  const url = raw.trim();
  if (!url || url.indexOf("//") === 0) return false;
  if (/^https?:\/\//i.test(url) || url.charAt(0) === "/") return true;
  return url.indexOf(":") === -1;
}

function sanitizeSvgTree(svgEl) {
  const nodes = [svgEl].concat(Array.prototype.slice.call(svgEl.querySelectorAll("*")));
  for (let i = 0; i < nodes.length; i++) {
    const el = nodes[i];
    const tag = (el.tagName || "").toLowerCase();
    if (tag === "script" || tag === "foreignobject") {
      if (el.parentNode) el.parentNode.removeChild(el);
      continue;
    }
    const attrs = Array.prototype.slice.call(el.attributes || []);
    for (let j = 0; j < attrs.length; j++) {
      const name = attrs[j].name;
      const val = (attrs[j].value || "").trim();
      if (/^on/i.test(name)) {
        el.removeAttribute(name);
      } else if (/^(xlink:)?href$/i.test(name) && /^(javascript|data|vbscript):/i.test(val)) {
        el.removeAttribute(name);
      }
    }
  }
}

function getViewBox(svgEl, rect) {
  const vb = svgEl.viewBox && svgEl.viewBox.baseVal;
  if (vb && vb.width > 0 && vb.height > 0) {
    return { x: vb.x, y: vb.y, width: vb.width, height: vb.height };
  }
  const raw = svgEl.getAttribute("viewBox");
  if (raw) {
    const parts = raw.trim().split(/[\s,]+/).map(parseFloat);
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
  const attrCx = parseFloat(el.getAttribute("data-eye-cx"));
  const attrCy = parseFloat(el.getAttribute("data-eye-cy"));
  if (Number.isFinite(attrCx) && Number.isFinite(attrCy)) {
    return { cx: attrCx, cy: attrCy, exact: true };
  }
  if (typeof el.getBBox === "function") {
    try {
      const box = el.getBBox();
      if (box && (box.width > 0 || box.height > 0)) {
        return {
          cx: box.x + box.width / 2,
          cy: box.y + box.height / 2,
          exact: true
        };
      }
    } catch (_) {}
  }
  const vb = getViewBox(svgEl);
  return { cx: vb.x + vb.width / 2, cy: vb.y + vb.height / 2, exact: false };
}

const trackedAvatars = new Set();
let pointerBound = false;
let externalTrackingActive = false;
let lastPointerX = 0;
let lastPointerY = 0;
let hasPointer = false;

function onPointerMove(e) {
  if (e.pointerType === "touch" || prefersReducedMotion()) return;
  lastPointerX = e.clientX;
  lastPointerY = e.clientY;
  hasPointer = true;
  if (externalTrackingActive) return;
  trackedAvatars.forEach(function (avatar) {
    avatar._trackPointer(e.clientX, e.clientY);
  });
}

export function setMascotBallTarget(clientX, clientY) {
  externalTrackingActive = true;
  if (prefersReducedMotion()) return;
  trackedAvatars.forEach(function (avatar) {
    avatar._trackTarget(clientX, clientY, 150);
  });
}

export function clearMascotBallTarget() {
  externalTrackingActive = false;
  if (hasPointer && !prefersReducedMotion()) {
    trackedAvatars.forEach(function (avatar) {
      avatar._trackTarget(lastPointerX, lastPointerY, 240);
    });
  } else {
    trackedAvatars.forEach(function (avatar) {
      avatar._centerPupils();
    });
  }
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

export class MascotAvatar extends HTMLElement {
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
    const next = typeof val === "string" ? val : "";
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
    const markup = (this._svgMarkup || "").trim();
    if (markup) {
      const key = "svg:" + markup;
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

      const parser = new DOMParser();
      const doc = parser.parseFromString(markup, "image/svg+xml");
      if (!doc || doc.querySelector("parsererror")) return;
      const root = doc.documentElement;
      if (!root || (root.tagName || "").toLowerCase() !== "svg") return;

      const svgEl = document.importNode(root, true);
      sanitizeSvgTree(svgEl);
      svgEl.setAttribute("aria-hidden", "true");
      this.appendChild(svgEl);

      this._svg = svgEl;
      this._mode = "svg";
      this._renderedKey = key;

      const eyeNodes = svgEl.querySelectorAll("[data-eye], [data-wink]");
      this._hasBlinkEyes = Boolean(svgEl.querySelector("[data-eye]"));
      this._eyes = Array.prototype.map.call(eyeNodes, function (el) {
        const center = resolveElementCenter(el, svgEl);
        el.style.transformOrigin = center.cx + "px " + center.cy + "px";
        return { el: el, cx: center.cx, cy: center.cy, exact: center.exact };
      });

      const pupilNodes = svgEl.querySelectorAll("[data-pupil]");
      this._pupils = Array.prototype.map.call(pupilNodes, function (el) {
        const center = resolveElementCenter(el, svgEl);
        const parsedMax = parseFloat(el.getAttribute("data-pupil-max"));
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

    const src = (this.getAttribute("src") || "").trim();
    const alt = this.getAttribute("alt") || "";
    if (src && isSafeImageUrl(src)) {
      const imgKey = "img:" + src + "\u0000" + alt;
      if (this._renderedKey === imgKey && this._mode === "img") return;
      this._unbindInteractions();
      this._clearDom();
      this._svg = null;
      this._pupils = [];
      this._eyes = [];
      this._hasBlinkEyes = false;

      const img = document.createElement("img");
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
    for (let i = 0; i < this._eyes.length; i++) {
      const eye = this._eyes[i];
      if (!eye.exact) {
        const center = resolveElementCenter(eye.el, this._svg);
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
    const self = this;
    const delay = 4200 + Math.random() * 2400;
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

  _triggerWink() {
    if (this._mode !== "svg" || prefersReducedMotion()) return;
    const self = this;
    this._ensureEyeOrigins();
    this._toggleClass("is-winking", true);
    clearTimeout(this._winkTimer);
    this._winkTimer = setTimeout(function () {
      self._toggleClass("is-winking", false);
    }, 320);
  }

  _handleClick() {
    this._triggerWink();
  }

  _centerPupils() {
    for (let i = 0; i < this._pupils.length; i++) {
      this._pupils[i].el.setAttribute("transform", "translate(0 0)");
    }
  }

  _trackPointer(clientX, clientY) {
    this._trackTarget(clientX, clientY, 240);
  }

  _trackTarget(clientX, clientY, distanceRamp = 240) {
    if (!this._svg || !this._pupils.length) return;
    const rect = this._svg.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    const vb = getViewBox(this._svg, rect);
    const scaleX = vb.width / rect.width;
    const scaleY = vb.height / rect.height;
    const ramp = distanceRamp > 0 ? distanceRamp : 240;

    for (let i = 0; i < this._pupils.length; i++) {
      const p = this._pupils[i];
      if (!p.exact) {
        const center = resolveElementCenter(p.el, this._svg);
        p.cx = center.cx;
        p.cy = center.cy;
        p.exact = center.exact;
      }
      const eyeX = rect.left + (p.cx - vb.x) / scaleX;
      const eyeY = rect.top + (p.cy - vb.y) / scaleY;
      const dx = clientX - eyeX;
      const dy = clientY - eyeY;
      const dist = Math.hypot(dx, dy);
      const pull = Math.min(1, dist / ramp);
      const tx = dist ? (dx / dist) * p.maxOffset * pull : 0;
      const ty = dist ? (dy / dist) * p.maxOffset * pull : 0;
      p.el.setAttribute("transform", "translate(" + tx.toFixed(2) + " " + ty.toFixed(2) + ")");
    }
  }
}

export function registerMascotAvatar() {
  if (window.customElements && !window.customElements.get("mascot-avatar")) {
    window.customElements.define("mascot-avatar", MascotAvatar);
  }
}
