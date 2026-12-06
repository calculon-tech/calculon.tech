// <pinball-stage> custom element: DOM, desktop/mobile layout, input, game lifecycle, and animation loop.
import {
  HIGH_SCORE_KEY,
  MIN_DESKTOP_WIDTH,
  SHRINK_SCALE,
  SUBMIT_OPT_KEY,
  USERNAME_KEY,
  clamp,
  formatScore,
  hasNudgeCookie,
  loadHighScore,
  loadStorage,
  prefersReducedMotion,
  saveStorage
} from "./storage.mjs";
import {
  buildConsoleBlade,
  buildSwitchUnit,
  renderPsText,
  renderTopText
} from "./rack.mjs";
import { scanTextTargets, stepPhysics } from "./physics.mjs";
import { drawStage } from "./renderer.mjs";
import {
  dismissNudge,
  fetchLeaderboard,
  setBoardStatus,
  submitScore,
  triggerLeaderboardNudge,
  updateScorePanel
} from "./leaderboard.mjs";

export class PinballStage extends HTMLElement {
  constructor() {
    super();
    this._mounted = false;
    this._enabled = false;
    this._isDesktop = false;
    this._mode = "idle"; // "idle" | "prompt" | "playing" | "gameover"
    this._promptSide = "left";
    this._tick = 0;

    this._leftPointers = new Set();
    this._rightPointers = new Set();

    // Mechanical arm deploy progress: 0 = parked on rack walls, 1 = extended into center table
    this._deploy = 0;
    this._deployTarget = 0;

    this._score = 0;
    this._highScore = loadHighScore();
    this._username = loadStorage(USERNAME_KEY, "");
    this._submitOptIn = loadStorage(SUBMIT_OPT_KEY, "false") === "true";
    this._globalBoard = [];
    this._globalTotal = 0;
    this._globalYou = null;
    this._boardStatus = "";

    this._balls = 3;
    this._combo = 1;
    this._hits = 0;
    this._hitLog = [];
    this._lastHitTime = 0;
    this._playSeconds = 0;
    this._nudged = hasNudgeCookie();

    this._leftPressed = false;
    this._rightPressed = false;
    this._flippers = [];
    this._rails = [];
    this._targets = [];
    this._mascotBumper = null;
    this._particles = [];
    this._floaters = [];
    this._ball = null;
    this._relaunchTimer = 0;
    this._stuckTimer = 0;
    this._launchDelayTimer = 0;

    this._rafId = 0;
    this._lastFrame = 0;
    this._sysTimer = 0;
    this._scanTimer = 0;
    this._observer = null;

    this._leftWing = null;
    this._rightWing = null;
    this._topPre = null;
    this._psPre = null;
    this._leds = [];
    this._canvas = null;
    this._ctx = null;
    this._promptCard = null;
    this._scorePanel = null;
    this._peekLeft = null;
    this._peekRight = null;
    this._touchLeft = null;
    this._touchRight = null;
    this._mobileBar = null;

    this._palette = null;
    this._playfield = {
      width: 0,
      height: 0,
      statusH: 36,
      leftWingW: 180,
      rightWingW: 180,
      tableLeft: 260,
      tableRight: 940,
      tableTop: 14,
      tableBottom: 680
    };

    this._onResize = this._handleResize.bind(this);
    this._onScroll = this._scheduleScan.bind(this);
    this._onKeyDown = this._handleKeyDown.bind(this);
    this._onKeyUp = this._handleKeyUp.bind(this);
    this._onLoop = this._loop.bind(this);
  }

  connectedCallback() {
    if (this._mounted) return;
    this._mounted = true;
    this._buildDOM();
    this._bindEvents();
    this._handleResize();
    this._startTimers();
    this._fetchLeaderboard();
  }

  disconnectedCallback() {
    this._unbindEvents();
    this._stopTimers();
    this._setGlobalState(false, false);
  }

  startPinball() {
    this._handleResize();
    if (!this._enabled) return;
    this._startGame();
  }

  _setGlobalState(active, playing) {
    window.__PINBALL_ACTIVE__ = Boolean(active);
    if (!document.documentElement) return;
    if (active) {
      document.documentElement.setAttribute("data-pinball-active", "true");
    } else {
      document.documentElement.removeAttribute("data-pinball-active");
    }
    if (playing) {
      document.documentElement.setAttribute("data-pinball-playing", "true");
    } else {
      document.documentElement.removeAttribute("data-pinball-playing");
    }
  }

  _buildDOM() {
    this.innerHTML = "";

    // Left Rack Wing: 1U Network Switch + top Console Blade + Vent Plate
    const leftWing = document.createElement("aside");
    leftWing.className = "pb-wing pb-wing--left";
    leftWing.setAttribute("aria-label", "Left server rack and pinball launch area");
    leftWing.setAttribute("title", "Click to play pinball");

    const leftSwitch = buildSwitchUnit("SW-01 · 10G-EDGE", "U01", 12, "L");
    const leftConsole = buildConsoleBlade("TOP · NODE-01", "U02–04", "pb-console-top");

    const leftPlayHint = document.createElement("div");
    leftPlayHint.className = "pb-rack-vent";
    leftPlayHint.innerHTML = '<span class="pb-vent-label">CLICK RACK TO PLAY PINBALL</span>';

    leftWing.appendChild(leftSwitch.el);
    leftWing.appendChild(leftConsole.el);
    leftWing.appendChild(leftPlayHint);

    // Right Rack Wing: 1U Network Switch + Persistent Scores/Leaderboard Box + ps Console Blade
    const rightWing = document.createElement("aside");
    rightWing.className = "pb-wing pb-wing--right";
    rightWing.setAttribute("aria-label", "Right server rack and pinball leaderboard");
    rightWing.setAttribute("title", "Click rack to play pinball");

    const rightSwitch = buildSwitchUnit("SW-02 · CORE-SFP", "U01", 12, "R");

    // Always-visible Scores & Leaderboard rack unit
    const scorePanel = document.createElement("section");
    scorePanel.className = "pb-rack-unit pb-scores-unit";
    scorePanel.setAttribute("aria-label", "Pinball Scores and Global Leaderboard");
    scorePanel.innerHTML =
      '<span class="pb-rack-ear pb-rack-ear--l"></span>' +
      '<div class="pb-scores-body">' +
        '<div class="pb-sb-hdr">' +
          '<span class="pb-sb-title">PINBALL SCORES</span>' +
          '<button type="button" class="pb-icon-btn" data-pb-action="quit" data-sb-quit hidden title="Exit pinball (Esc)" aria-label="Exit pinball">&times;</button>' +
        '</div>' +
        // Active game live display (shown only while playing)
        '<div class="pb-sb-live" data-sb-live hidden>' +
          '<div class="pb-sb-display">' +
            '<span class="pb-sb-label">LIVE SCORE</span>' +
            '<strong class="pb-sb-digits" data-sb-score>000000</strong>' +
          '</div>' +
          '<div class="pb-sb-grid">' +
            '<div class="pb-sb-cell"><span class="pb-sb-k">BALL</span><strong class="pb-sb-v" data-sb-balls>3</strong></div>' +
            '<div class="pb-sb-cell"><span class="pb-sb-k">MULT</span><strong class="pb-sb-v" data-sb-combo>1x</strong></div>' +
            '<div class="pb-sb-cell"><span class="pb-sb-k">HITS</span><strong class="pb-sb-v" data-sb-hits>0</strong></div>' +
            '<div class="pb-sb-cell"><span class="pb-sb-k">RANK</span><strong class="pb-sb-v" data-sb-live-rank>--</strong></div>' +
          '</div>' +
          '<ul class="pb-sb-hitlog" data-sb-log></ul>' +
        '</div>' +
        // Player high score + optional submit checkbox (always visible!)
        '<div class="pb-sb-you">' +
          '<div class="pb-sb-you-row">' +
            '<span class="pb-sb-k">YOUR HIGH SCORE</span>' +
            '<strong class="pb-sb-you-val" data-sb-best>000000</strong>' +
          '</div>' +
          '<div class="pb-sb-you-meta" data-sb-you-rank>Play to set a score</div>' +
          '<div class="pb-sb-nudge" data-sb-nudge hidden>' +
            '<span>Nice run! Upload your high score to the leaderboard.</span>' +
            '<button type="button" class="pb-nudge-close" data-pb-action="dismiss-nudge" aria-label="Dismiss reminder">&times;</button>' +
          '</div>' +
          '<label class="pb-sb-check">' +
            '<input type="checkbox" data-sb-optin />' +
            '<span>Submit to leaderboard</span>' +
          '</label>' +
          '<form class="pb-sb-form" data-sb-form hidden>' +
            '<input type="text" class="pb-sb-input" data-sb-name maxlength="12" autocomplete="off" spellcheck="false" placeholder="username (12)" aria-label="Leaderboard username (12 characters max)" />' +
            '<button type="submit" class="pb-sb-submit" data-sb-submit>Post</button>' +
          '</form>' +
          '<div class="pb-sb-status" data-sb-status hidden></div>' +
        '</div>' +
        // Global rankings (always visible!)
        '<div class="pb-sb-global">' +
          '<div class="pb-sb-global-hdr">' +
            '<span class="pb-sb-k">GLOBAL RANKING</span>' +
            '<span class="pb-sb-total" data-sb-total></span>' +
          '</div>' +
          '<ol class="pb-sb-board" data-sb-board><li class="pb-sb-empty">Loading scores...</li></ol>' +
        '</div>' +
      '</div>' +
      '<span class="pb-rack-ear pb-rack-ear--r"></span>';

    const rightConsole = buildConsoleBlade("PS · DAEMONS", "U05–07", "pb-console-ps");

    rightWing.appendChild(rightSwitch.el);
    rightWing.appendChild(scorePanel);
    rightWing.appendChild(rightConsole.el);

    // Full-viewport canvas for mechanical arms, flippers, cabinet rails, ball, sparks, and word flashes
    const canvas = document.createElement("canvas");
    canvas.className = "pb-canvas";
    canvas.setAttribute("aria-hidden", "true");

    // Mobile peeking-paddle tap targets (barely peeking on left/right edges when idle)
    const peekLeft = document.createElement("button");
    peekLeft.type = "button";
    peekLeft.className = "pb-peek pb-peek--left";
    peekLeft.setAttribute("aria-label", "Open pinball menu");

    const peekRight = document.createElement("button");
    peekRight.type = "button";
    peekRight.className = "pb-peek pb-peek--right";
    peekRight.setAttribute("aria-label", "Open pinball menu");

    // Mobile multi-touch flipper zones (active only while playing on mobile)
    const touchLeft = document.createElement("div");
    touchLeft.className = "pb-touch-zone pb-touch-zone--left";
    touchLeft.hidden = true;
    touchLeft.setAttribute("aria-hidden", "true");

    const touchRight = document.createElement("div");
    touchRight.className = "pb-touch-zone pb-touch-zone--right";
    touchRight.hidden = true;
    touchRight.setAttribute("aria-hidden", "true");

    // Mobile compact top score bar (shown while playing on mobile)
    const mobileBar = document.createElement("div");
    mobileBar.className = "pb-mobile-bar";
    mobileBar.hidden = true;
    mobileBar.innerHTML =
      '<div class="pb-mb-stats">' +
        '<span class="pb-mb-score" data-mb-score>000000</span>' +
        '<span class="pb-mb-pill">BALL <strong data-mb-balls>3</strong></span>' +
        '<span class="pb-mb-pill"><strong data-mb-combo>1x</strong></span>' +
      '</div>' +
      '<div class="pb-mb-actions">' +
        '<button type="button" class="pb-mb-btn" data-pb-action="nudge">Nudge</button>' +
        '<button type="button" class="pb-icon-btn" data-pb-action="quit" aria-label="Exit pinball">&times;</button>' +
      '</div>';

    // Start / Game-over prompt card
    const promptCard = document.createElement("div");
    promptCard.className = "pb-prompt";
    promptCard.hidden = true;
    promptCard.innerHTML =
      '<div class="pb-prompt-hdr">' +
        '<span class="pb-prompt-title">PINBALL // PLAY</span>' +
        '<button type="button" class="pb-icon-btn" data-pb-action="close" aria-label="Close pinball menu">&times;</button>' +
      '</div>' +
      '<p class="pb-prompt-copy" data-pb-copy>Bounce the ball off the text on screen. Hit the mascot for +100 bonus.</p>' +
      '<div class="pb-prompt-stats" data-pb-stats hidden></div>' +
      '<div class="pb-prompt-actions">' +
        '<button type="button" class="pb-start-btn" data-pb-action="start">&#9654; Start Pinball</button>' +
      '</div>' +
      '<div class="pb-keys pb-keys--desktop">' +
        '<span><kbd>Z</kbd>/<kbd>A</kbd>/<kbd>&larr;</kbd> left</span>' +
        '<span><kbd>/</kbd>/<kbd>D</kbd>/<kbd>&rarr;</kbd> right</span>' +
        '<span><kbd>Space</kbd> launch</span>' +
        '<span><kbd>Esc</kbd> quit</span>' +
      '</div>' +
      '<div class="pb-keys pb-keys--mobile">' +
        '<span>Touch left half &rarr; left flipper</span>' +
        '<span>Touch right half &rarr; right flipper</span>' +
      '</div>' +
      '<div class="pb-prompt-mobile-lb" data-pb-mobile-lb>' +
        '<div class="pb-sb-you-row">' +
          '<span class="pb-sb-k">YOUR HIGH SCORE</span>' +
          '<strong class="pb-sb-you-val" data-mb-best>000000</strong>' +
        '</div>' +
        '<div class="pb-sb-nudge" data-mb-nudge hidden>' +
          '<span>Nice run! Upload your high score to the leaderboard.</span>' +
          '<button type="button" class="pb-nudge-close" data-pb-action="dismiss-nudge" aria-label="Dismiss reminder">&times;</button>' +
        '</div>' +
        '<label class="pb-sb-check">' +
          '<input type="checkbox" data-mb-optin />' +
          '<span>Submit to leaderboard</span>' +
        '</label>' +
        '<form class="pb-sb-form" data-mb-form hidden>' +
          '<input type="text" class="pb-sb-input" data-mb-name maxlength="12" autocomplete="off" spellcheck="false" placeholder="username (12)" aria-label="Leaderboard username (12 characters max)" />' +
          '<button type="submit" class="pb-sb-submit" data-mb-submit>Post</button>' +
        '</form>' +
        '<div class="pb-sb-status" data-mb-status hidden></div>' +
        '<ol class="pb-sb-board" data-mb-board></ol>' +
      '</div>';

    this.appendChild(leftWing);
    this.appendChild(rightWing);
    this.appendChild(peekLeft);
    this.appendChild(peekRight);
    this.appendChild(touchLeft);
    this.appendChild(touchRight);
    this.appendChild(canvas);
    this.appendChild(mobileBar);
    this.appendChild(promptCard);

    this._leftWing = leftWing;
    this._rightWing = rightWing;
    this._peekLeft = peekLeft;
    this._peekRight = peekRight;
    this._touchLeft = touchLeft;
    this._touchRight = touchRight;
    this._mobileBar = mobileBar;
    this._topPre = leftConsole.pre;
    this._psPre = rightConsole.pre;
    this._leds = leftSwitch.leds.concat(rightSwitch.leds);
    this._canvas = canvas;
    this._ctx = canvas.getContext("2d");
    this._promptCard = promptCard;
    this._scorePanel = scorePanel;

    this._mbScore = mobileBar.querySelector("[data-mb-score]");
    this._mbBalls = mobileBar.querySelector("[data-mb-balls]");
    this._mbCombo = mobileBar.querySelector("[data-mb-combo]");
    this._mbBest = promptCard.querySelector("[data-mb-best]");
    this._mbNudge = promptCard.querySelector("[data-mb-nudge]");
    this._mbOptIn = promptCard.querySelector("[data-mb-optin]");
    this._mbForm = promptCard.querySelector("[data-mb-form]");
    this._mbName = promptCard.querySelector("[data-mb-name]");
    this._mbSubmit = promptCard.querySelector("[data-mb-submit]");
    this._mbStatus = promptCard.querySelector("[data-mb-status]");
    this._mbBoard = promptCard.querySelector("[data-mb-board]");

    this._sbQuit = scorePanel.querySelector("[data-sb-quit]");
    this._sbLive = scorePanel.querySelector("[data-sb-live]");
    this._sbScore = scorePanel.querySelector("[data-sb-score]");
    this._sbBalls = scorePanel.querySelector("[data-sb-balls]");
    this._sbCombo = scorePanel.querySelector("[data-sb-combo]");
    this._sbHits = scorePanel.querySelector("[data-sb-hits]");
    this._sbLiveRank = scorePanel.querySelector("[data-sb-live-rank]");
    this._sbLog = scorePanel.querySelector("[data-sb-log]");
    this._sbBest = scorePanel.querySelector("[data-sb-best]");
    this._sbYouRank = scorePanel.querySelector("[data-sb-you-rank]");
    this._sbNudge = scorePanel.querySelector("[data-sb-nudge]");
    this._sbOptIn = scorePanel.querySelector("[data-sb-optin]");
    this._sbForm = scorePanel.querySelector("[data-sb-form]");
    this._sbName = scorePanel.querySelector("[data-sb-name]");
    this._sbSubmit = scorePanel.querySelector("[data-sb-submit]");
    this._sbStatus = scorePanel.querySelector("[data-sb-status]");
    this._sbBoard = scorePanel.querySelector("[data-sb-board]");
    this._sbTotal = scorePanel.querySelector("[data-sb-total]");

    if (this._sbOptIn) this._sbOptIn.checked = this._submitOptIn;
    if (this._sbName) this._sbName.value = this._username.slice(0, 12);
    if (this._sbForm) this._sbForm.hidden = !this._submitOptIn;
    if (this._mbOptIn) this._mbOptIn.checked = this._submitOptIn;
    if (this._mbName) this._mbName.value = this._username.slice(0, 12);
    if (this._mbForm) this._mbForm.hidden = !this._submitOptIn;

    this._updateReadouts();
    this._updateScorePanel();
  }

  _bindEvents() {
    const self = this;

    // Prevent clicks inside the persistent score panel from triggering side-wing start/flippers
    this._onScorePanelDown = function (e) {
      e.stopPropagation();
    };
    this._scorePanel.addEventListener("pointerdown", this._onScorePanelDown);

    this._onLeftDown = function (e) {
      if (e.button !== 0) return;
      if (self._mode === "playing") {
        e.preventDefault();
        self._leftPressed = true;
        self._pulseLed("ACT");
      } else {
        self._openPrompt("left");
      }
    };
    this._onLeftUp = function () {
      self._leftPressed = false;
    };

    this._onRightDown = function (e) {
      if (e.button !== 0) return;
      if (e.target && e.target.closest && e.target.closest(".pb-scores-unit")) return;
      if (self._mode === "playing") {
        e.preventDefault();
        self._rightPressed = true;
        self._pulseLed("ACT");
      } else {
        self._openPrompt("right");
      }
    };
    this._onRightUp = function () {
      self._rightPressed = false;
    };

    this._leftWing.addEventListener("pointerdown", this._onLeftDown);
    this._rightWing.addEventListener("pointerdown", this._onRightDown);
    window.addEventListener("pointerup", this._onLeftUp);
    window.addEventListener("pointerup", this._onRightUp);

    // Mobile peeking paddle buttons open the exact same start flow
    this._onPeekLeft = function (e) {
      e.stopPropagation();
      self._openPrompt("left");
    };
    this._onPeekRight = function (e) {
      e.stopPropagation();
      self._openPrompt("right");
    };
    this._peekLeft.addEventListener("click", this._onPeekLeft);
    this._peekRight.addEventListener("click", this._onPeekRight);

    // Mobile multi-touch flipper zones (independent left & right thumb tracking)
    this._onTouchLeftDown = function (e) {
      e.preventDefault();
      self._leftPointers.add(e.pointerId);
      self._leftPressed = true;
      if (e.currentTarget.setPointerCapture) {
        try { e.currentTarget.setPointerCapture(e.pointerId); } catch (_) {}
      }
    };
    this._onTouchLeftUp = function (e) {
      self._leftPointers.delete(e.pointerId);
      self._leftPressed = self._leftPointers.size > 0;
    };
    this._onTouchRightDown = function (e) {
      e.preventDefault();
      self._rightPointers.add(e.pointerId);
      self._rightPressed = true;
      if (e.currentTarget.setPointerCapture) {
        try { e.currentTarget.setPointerCapture(e.pointerId); } catch (_) {}
      }
    };
    this._onTouchRightUp = function (e) {
      self._rightPointers.delete(e.pointerId);
      self._rightPressed = self._rightPointers.size > 0;
    };
    this._touchLeft.addEventListener("pointerdown", this._onTouchLeftDown);
    this._touchLeft.addEventListener("pointerup", this._onTouchLeftUp);
    this._touchLeft.addEventListener("pointercancel", this._onTouchLeftUp);
    this._touchRight.addEventListener("pointerdown", this._onTouchRightDown);
    this._touchRight.addEventListener("pointerup", this._onTouchRightUp);
    this._touchRight.addEventListener("pointercancel", this._onTouchRightUp);

    this._onActionClick = function (e) {
      const btn = e.target && e.target.closest ? e.target.closest("[data-pb-action]") : null;
      if (!btn) return;
      e.stopPropagation();
      const action = btn.getAttribute("data-pb-action");
      if (action === "start") {
        self._startGame();
      } else if (action === "close" || action === "quit") {
        self._exitGame();
      } else if (action === "dismiss-nudge") {
        self._dismissNudge();
      } else if (action === "nudge") {
        if (!self._ball && self._balls > 0 && !self._launchDelayTimer) {
          self._relaunchTimer = 0;
          self._launchBall();
        } else if (self._ball) {
          self._ball.vy -= 140;
          self._ball.vx += (Math.random() - 0.5) * 140;
        }
      }
    };
    this._promptCard.addEventListener("click", this._onActionClick);
    this._scorePanel.addEventListener("click", this._onActionClick);
    this._mobileBar.addEventListener("click", this._onActionClick);

    this._onOptInChange = function (e) {
      const checked = Boolean(e.target && e.target.checked);
      self._submitOptIn = checked;
      saveStorage(SUBMIT_OPT_KEY, checked ? "true" : "false");
      if (checked) {
        self._dismissNudge();
      }
      if (self._sbOptIn) self._sbOptIn.checked = checked;
      if (self._mbOptIn) self._mbOptIn.checked = checked;
      if (self._sbForm) self._sbForm.hidden = !checked;
      if (self._mbForm) self._mbForm.hidden = !checked;
      const targetInput = self._isDesktop ? self._sbName : self._mbName;
      if (checked && targetInput && !targetInput.value) {
        targetInput.focus();
      }
    };
    if (this._sbOptIn) this._sbOptIn.addEventListener("change", this._onOptInChange);
    if (this._mbOptIn) this._mbOptIn.addEventListener("change", this._onOptInChange);

    this._onFormSubmit = function (e) {
      e.preventDefault();
      const inputEl = e.target === self._mbForm ? self._mbName : self._sbName;
      if (inputEl) {
        if (self._sbName && inputEl !== self._sbName) self._sbName.value = inputEl.value;
        if (self._mbName && inputEl !== self._mbName) self._mbName.value = inputEl.value;
      }
      self._submitScore(true);
    };
    if (this._sbForm) this._sbForm.addEventListener("submit", this._onFormSubmit);
    if (this._mbForm) this._mbForm.addEventListener("submit", this._onFormSubmit);

    window.addEventListener("resize", this._onResize, { passive: true });
    window.addEventListener("keydown", this._onKeyDown, true);
    window.addEventListener("keyup", this._onKeyUp, true);

    const viewport = document.getElementById("term-viewport");
    if (viewport) {
      viewport.addEventListener("scroll", this._onScroll, { passive: true });
    }

    const session = document.getElementById("term-session");
    if (session && window.MutationObserver) {
      this._observer = new MutationObserver(function () {
        if (self._mode === "playing") self._scheduleScan();
      });
      this._observer.observe(session, {
        childList: true,
        subtree: true,
        characterData: true
      });
    }
  }

  _unbindEvents() {
    if (this._scorePanel) {
      this._scorePanel.removeEventListener("pointerdown", this._onScorePanelDown);
      this._scorePanel.removeEventListener("click", this._onActionClick);
    }
    if (this._leftWing) this._leftWing.removeEventListener("pointerdown", this._onLeftDown);
    if (this._rightWing) this._rightWing.removeEventListener("pointerdown", this._onRightDown);
    window.removeEventListener("pointerup", this._onLeftUp);
    window.removeEventListener("pointerup", this._onRightUp);
    if (this._peekLeft) this._peekLeft.removeEventListener("click", this._onPeekLeft);
    if (this._peekRight) this._peekRight.removeEventListener("click", this._onPeekRight);
    if (this._touchLeft) {
      this._touchLeft.removeEventListener("pointerdown", this._onTouchLeftDown);
      this._touchLeft.removeEventListener("pointerup", this._onTouchLeftUp);
      this._touchLeft.removeEventListener("pointercancel", this._onTouchLeftUp);
    }
    if (this._touchRight) {
      this._touchRight.removeEventListener("pointerdown", this._onTouchRightDown);
      this._touchRight.removeEventListener("pointerup", this._onTouchRightUp);
      this._touchRight.removeEventListener("pointercancel", this._onTouchRightUp);
    }
    if (this._mobileBar) this._mobileBar.removeEventListener("click", this._onActionClick);
    if (this._promptCard) this._promptCard.removeEventListener("click", this._onActionClick);
    if (this._sbOptIn) this._sbOptIn.removeEventListener("change", this._onOptInChange);
    if (this._mbOptIn) this._mbOptIn.removeEventListener("change", this._onOptInChange);
    if (this._sbForm) this._sbForm.removeEventListener("submit", this._onFormSubmit);
    if (this._mbForm) this._mbForm.removeEventListener("submit", this._onFormSubmit);
    window.removeEventListener("resize", this._onResize);
    window.removeEventListener("keydown", this._onKeyDown, true);
    window.removeEventListener("keyup", this._onKeyUp, true);
    const viewport = document.getElementById("term-viewport");
    if (viewport) viewport.removeEventListener("scroll", this._onScroll);
    if (this._observer) {
      this._observer.disconnect();
      this._observer = null;
    }
  }

  _fetchLeaderboard() {
    fetchLeaderboard(this);
  }

  _submitScore(fromUserAction) {
    submitScore(this, fromUserAction);
  }

  _setBoardStatus(msg, isErr) {
    setBoardStatus(this, msg, isErr);
  }

  _triggerLeaderboardNudge() {
    triggerLeaderboardNudge(this);
  }

  _dismissNudge() {
    dismissNudge(this);
  }

  _startTimers() {
    const self = this;
    this._sysTimer = window.setInterval(function () {
      if (!self._enabled) return;
      if (prefersReducedMotion() && self._mode !== "playing") return;
      self._tick++;
      self._updateReadouts();
    }, 1600);

    this._lastFrame = performance.now();
    this._rafId = window.requestAnimationFrame(this._onLoop);
  }

  _stopTimers() {
    if (this._sysTimer) clearInterval(this._sysTimer);
    if (this._scanTimer) clearTimeout(this._scanTimer);
    if (this._launchDelayTimer) clearTimeout(this._launchDelayTimer);
    if (this._rafId) cancelAnimationFrame(this._rafId);
    this._sysTimer = 0;
    this._scanTimer = 0;
    this._launchDelayTimer = 0;
    this._rafId = 0;
  }

  _readPalette() {
    const host = document.getElementById("term-viewport") || document.documentElement;
    const cs = window.getComputedStyle(host);
    const get = function (name, fallback) {
      const v = cs.getPropertyValue(name);
      return v ? v.trim() : fallback;
    };
    this._palette = {
      gold: get("--gold", "#e69500"),
      goldBright: get("--gold-bright", "#ffd84a"),
      accent: get("--accent", "#9a5600"),
      ink: get("--ink", "#1f1409"),
      inkMuted: get("--ink-muted", "#614930"),
      inkSubtle: get("--ink-subtle", "#7e6346"),
      border: get("--border", "#d8c6a6"),
      borderStrong: get("--border-strong", "#b99969"),
      surface: get("--surface", "#fffdf7"),
      paneHeader: get("--pane-header", "#f3ead6"),
      bg: get("--bg", "#faf4e8"),
      lampGlow: get("--lamp-glow", "rgba(230, 149, 0, 0.45)")
    };
  }

  _handleResize() {
    const w = window.innerWidth;
    const h = window.innerHeight;
    this._isDesktop = w >= MIN_DESKTOP_WIDTH;
    this._enabled = w >= 300;
    this.classList.toggle("is-enabled", this._enabled);
    this.classList.toggle("is-desktop", this._isDesktop);
    this.classList.toggle("is-mobile", !this._isDesktop);

    if (!this._enabled) {
      if (this._mode !== "idle") this._exitGame();
      return;
    }

    this._readPalette();

    const statusbar = document.getElementById("tui-statusbar");
    const statusH = statusbar ? statusbar.getBoundingClientRect().height : 36;
    const playing = this._mode === "playing";

    let tableLeft, tableRight, tableTop, tableBottom;
    let idleWingW = 0;
    let leftWingW = 0;
    let rightWingW = 0;

    if (this._isDesktop) {
      const baseTermW = Math.min(820, w - 240);
      const shrunkTermW = Math.round(baseTermW * SHRINK_SCALE);
      const tableW = clamp(shrunkTermW + 52, 540, Math.min(680, w - 420));
      tableLeft = Math.round((w - tableW) / 2);
      tableRight = tableLeft + tableW;
      tableTop = 14;
      tableBottom = Math.round(h - statusH - 12);

      idleWingW = Math.max(0, Math.floor((w - baseTermW) / 2 - 10));
      const playLeftW = Math.max(0, Math.floor(tableLeft - 12));
      const playRightW = Math.max(0, Math.floor(w - tableRight - 12));
      leftWingW = playing ? playLeftW : idleWingW;
      rightWingW = playing ? playRightW : idleWingW;
    } else {
      tableLeft = 8;
      tableRight = w - 8;
      tableTop = 52;
      tableBottom = Math.round(h - statusH - 10);
    }

    this._leftWing.style.width = leftWingW + "px";
    this._rightWing.style.width = rightWingW + "px";
    this._leftWing.style.bottom = statusH + "px";
    this._rightWing.style.bottom = statusH + "px";

    this._playfield = {
      width: w,
      height: h,
      statusH: statusH,
      leftWingW: leftWingW,
      rightWingW: rightWingW,
      idleWingW: idleWingW,
      tableLeft: tableLeft,
      tableRight: tableRight,
      tableTop: tableTop,
      tableBottom: tableBottom
    };

    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    this._canvas.width = Math.round(w * dpr);
    this._canvas.height = Math.round(h * dpr);
    this._canvas.style.width = w + "px";
    this._canvas.style.height = h + "px";
    this._ctx.setTransform(dpr, 0, 0, dpr, 0, 0);

    this._buildGeometry();
    this._positionOverlays();
    if (playing) {
      this._scanTextTargets();
    }
  }

  _buildGeometry() {
    const pf = this._playfield;
    const w = pf.width;
    const tl = pf.tableLeft;
    const tr = pf.tableRight;
    const tt = pf.tableTop;
    const tb = pf.tableBottom;
    const centerX = (tl + tr) / 2;
    const tableW = tr - tl;

    let flipperLen, drainHalfGap, deployedY, parkedLen, parkedY, parkedLeftX, parkedRightX;

    if (this._isDesktop) {
      flipperLen = clamp(tableW * 0.21, 102, 128);
      drainHalfGap = Math.round(flipperLen + 26);
      deployedY = tb - 44;

      parkedLen = clamp(pf.idleWingW * 0.44, 62, 92);
      parkedY = tb - 92;
      parkedLeftX = clamp(pf.idleWingW * 0.42, 48, Math.max(54, pf.idleWingW - parkedLen * 0.65));
      parkedRightX = w - clamp(pf.idleWingW * 0.42, 48, Math.max(54, pf.idleWingW - parkedLen * 0.65));
    } else {
      // Mobile: full-width table flippers when playing; tips barely peeking on edges when idle!
      flipperLen = clamp(tableW * 0.34, 72, 118);
      drainHalfGap = Math.round(flipperLen + 20);
      deployedY = tb - 38;

      parkedLen = clamp(tableW * 0.24, 58, 84);
      parkedY = tb - 76;
      parkedLeftX = -parkedLen + 26;
      parkedRightX = w + parkedLen - 26;
    }

    const deployedLeftX = centerX - drainHalfGap;
    const deployedRightX = centerX + drainHalfGap;

    const prevAngles = this._flippers.map(function (f) { return f.angle; });

    this._flippers = [
      {
        id: "left",
        side: "left",
        baseX: 0,
        baseY: tb - 122,
        parkedX: parkedLeftX,
        parkedY: parkedY,
        parkedLen: parkedLen,
        deployedX: deployedLeftX,
        deployedY: deployedY,
        deployedLen: flipperLen,
        x: deployedLeftX,
        y: deployedY,
        length: flipperLen,
        radius: this._isDesktop ? 8 : 7,
        restAngle: 0.40,
        activeAngle: -0.54,
        angle: prevAngles[0] !== undefined ? prevAngles[0] : 0.40,
        omega: 0
      },
      {
        id: "right",
        side: "right",
        baseX: w,
        baseY: tb - 122,
        parkedX: parkedRightX,
        parkedY: parkedY,
        parkedLen: parkedLen,
        deployedX: deployedRightX,
        deployedY: deployedY,
        deployedLen: flipperLen,
        x: deployedRightX,
        y: deployedY,
        length: flipperLen,
        radius: this._isDesktop ? 8 : 7,
        restAngle: Math.PI - 0.40,
        activeAngle: Math.PI + 0.54,
        angle: prevAngles[1] !== undefined ? prevAngles[1] : Math.PI - 0.40,
        omega: 0
      }
    ];

    const corner = this._isDesktop ? 62 : 42;
    const chuteDrop = this._isDesktop ? 82 : 66;
    this._rails = [
      { ax: tl, ay: deployedY - chuteDrop, bx: deployedLeftX - 3, by: deployedY - 2 },
      { ax: tr, ay: deployedY - chuteDrop, bx: deployedRightX + 3, by: deployedY - 2 },
      { ax: tl, ay: tt + corner, bx: tl + corner, by: tt },
      { ax: tr - corner, ay: tt, bx: tr, by: tt + corner },
      { ax: tl, ay: deployedY - 190, bx: tl + 14, by: deployedY - 156 },
      { ax: tl + 14, ay: deployedY - 156, bx: tl, by: deployedY - 122 },
      { ax: tr, ay: deployedY - 190, bx: tr - 14, by: deployedY - 156 },
      { ax: tr - 14, ay: deployedY - 156, bx: tr, by: deployedY - 122 }
    ];
  }

  _positionOverlays() {
    const pf = this._playfield;
    if (this._promptCard) {
      if (this._isDesktop) {
        const margin = 16;
        this._promptCard.style.transform = "";
        if (this._promptSide === "left") {
          this._promptCard.style.left = Math.max(margin, Math.floor((pf.leftWingW - 236) / 2)) + "px";
          this._promptCard.style.right = "auto";
        } else {
          this._promptCard.style.right = Math.max(margin, Math.floor((pf.rightWingW - 236) / 2)) + "px";
          this._promptCard.style.left = "auto";
        }
      } else {
        this._promptCard.style.left = "50%";
        this._promptCard.style.right = "auto";
        this._promptCard.style.transform = "translateX(-50%)";
      }
    }
    const showMobilePlay = !this._isDesktop && this._mode === "playing";
    const showMobilePeek = !this._isDesktop && this._mode === "idle";
    if (this._touchLeft) this._touchLeft.hidden = !showMobilePlay;
    if (this._touchRight) this._touchRight.hidden = !showMobilePlay;
    if (this._mobileBar) this._mobileBar.hidden = !showMobilePlay;
    if (this._peekLeft) this._peekLeft.hidden = !showMobilePeek;
    if (this._peekRight) this._peekRight.hidden = !showMobilePeek;
  }

  _openPrompt(side) {
    if (!this._enabled) return;
    this._promptSide = side || "left";
    this._mode = "prompt";
    this._deployTarget = 0;
    this._setGlobalState(true, false);
    this._handleResize();

    const copy = this._promptCard.querySelector("[data-pb-copy]");
    const stats = this._promptCard.querySelector("[data-pb-stats]");
    const startBtn = this._promptCard.querySelector('[data-pb-action="start"]');
    if (copy) copy.textContent = "Bounce the ball off the text on screen. Hit the mascot for +100 bonus.";
    if (stats) stats.hidden = true;
    if (startBtn) startBtn.innerHTML = "&#9654; Start Pinball";

    this._promptCard.hidden = false;
    this.classList.add("is-prompt");
    this.classList.remove("is-playing");

    const input = document.getElementById("term-input");
    if (input && document.activeElement === input) input.blur();
  }

  _showGameOver() {
    this._mode = "gameover";
    this._deployTarget = 0;
    this._leftPressed = false;
    this._rightPressed = false;
    this._leftPointers.clear();
    this._rightPointers.clear();
    this._ball = null;
    if (this._score > this._highScore) {
      this._highScore = this._score;
      saveStorage(HIGH_SCORE_KEY, this._highScore);
    }
    this._updateScorePanel();

    // If user opted in to leaderboard submission and has a valid username, auto-submit!
    if (this._submitOptIn && this._username && this._highScore > 0) {
      this._submitScore(false);
    }

    const copy = this._promptCard.querySelector("[data-pb-copy]");
    const stats = this._promptCard.querySelector("[data-pb-stats]");
    const startBtn = this._promptCard.querySelector('[data-pb-action="start"]');
    if (copy) copy.textContent = "All balls drained. Play another round?";
    if (stats) {
      stats.hidden = false;
      stats.textContent = "SCORE " + formatScore(this._score) + "  ·  BEST " + formatScore(this._highScore);
    }
    if (startBtn) startBtn.innerHTML = "&#9654; Play Again";

    this._promptSide = "left";
    this._setGlobalState(true, false);
    this._handleResize();

    this._promptCard.hidden = false;
    this.classList.add("is-prompt");
    this.classList.remove("is-playing");
  }

  _startGame() {
    if (!this._enabled) return;
    const self = this;
    this._readPalette();
    this._mode = "playing";
    this._deployTarget = 1;
    this._score = 0;
    this._balls = 3;
    this._combo = 1;
    this._hits = 0;
    this._hitLog = [];
    this._lastHitTime = 0;
    this._particles = [];
    this._floaters = [];
    this._leftPressed = false;
    this._rightPressed = false;
    this._relaunchTimer = 0;
    this._stuckTimer = 0;
    this._ball = null;

    this._setGlobalState(true, true);
    this._promptCard.hidden = true;
    this.classList.remove("is-prompt");
    this.classList.add("is-playing");

    const input = document.getElementById("term-input");
    if (input && document.activeElement === input) input.blur();

    this._handleResize();
    this._updateScorePanel();
    this._updateReadouts();
    this._pulseAllLeds();

    // Wait for the mechanical arms + terminal CSS shrink animation to settle
    if (this._launchDelayTimer) clearTimeout(this._launchDelayTimer);
    const delay = prefersReducedMotion() ? 20 : 380;
    this._launchDelayTimer = window.setTimeout(function () {
      self._launchDelayTimer = 0;
      if (self._mode !== "playing") return;
      self._scanTextTargets();
      self._launchBall();
    }, delay);
  }

  _exitGame() {
    if (this._launchDelayTimer) {
      clearTimeout(this._launchDelayTimer);
      this._launchDelayTimer = 0;
    }
    this._mode = "idle";
    this._deployTarget = 0;
    this._ball = null;
    this._leftPressed = false;
    this._rightPressed = false;
    this._particles = [];
    this._floaters = [];
    this._targets = [];
    this._mascotBumper = null;
    this._promptCard.hidden = true;
    this.classList.remove("is-prompt");
    this.classList.remove("is-playing");
    this._setGlobalState(false, false);
    this._handleResize();
    this._updateScorePanel();
    this._updateReadouts();
  }

  _launchBall() {
    const pf = this._playfield;
    const launchFromRight = this._balls % 2 === 1;
    const x = launchFromRight ? pf.tableRight - 22 : pf.tableLeft + 22;
    const y = pf.tableBottom - 140;
    const vx = launchFromRight ? -(190 + Math.random() * 110) : (190 + Math.random() * 110);
    const vy = -(760 + Math.random() * 140);

    this._ball = {
      x: x,
      y: y,
      vx: vx,
      vy: vy,
      r: 8.5,
      trail: []
    };
    this._stuckTimer = 0;
    this._pulseLed("10G");
    this._spawnParticles(x, y, 10, this._palette.goldBright);
  }

  _scheduleScan() {
    const self = this;
    if (this._scanTimer) clearTimeout(this._scanTimer);
    this._scanTimer = setTimeout(function () {
      self._scanTimer = 0;
      if (self._mode === "playing") self._scanTextTargets();
    }, 90);
  }

  _scanTextTargets() {
    const scanned = scanTextTargets(this._playfield);
    this._targets = scanned.targets;
    this._mascotBumper = scanned.mascotBumper;
  }

  _handleKeyDown(e) {
    if (!this._enabled || this._mode === "idle") return;

    // Never hijack typing inside the leaderboard username input
    const t = e.target;
    if (t && (t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) {
      return;
    }

    if (e.key === "Escape") {
      e.preventDefault();
      e.stopPropagation();
      this._exitGame();
      return;
    }

    if (this._mode === "prompt" || this._mode === "gameover") {
      if (e.key === "Enter" || e.key === " ") {
        e.preventDefault();
        e.stopPropagation();
        this._startGame();
      }
      return;
    }

    if (this._mode !== "playing") return;

    const code = e.code;
    const key = (e.key || "").toLowerCase();

    if (code === "ArrowLeft" || code === "ShiftLeft" || key === "a" || key === "z") {
      e.preventDefault();
      e.stopPropagation();
      if (!this._leftPressed) this._pulseLed("ACT");
      this._leftPressed = true;
      return;
    }

    if (code === "ArrowRight" || code === "ShiftRight" || key === "d" || key === "/") {
      e.preventDefault();
      e.stopPropagation();
      if (!this._rightPressed) this._pulseLed("ACT");
      this._rightPressed = true;
      return;
    }

    if (code === "Space" || key === " ") {
      e.preventDefault();
      e.stopPropagation();
      if (!this._ball && this._balls > 0 && !this._launchDelayTimer) {
        this._relaunchTimer = 0;
        this._launchBall();
      } else if (this._ball) {
        this._ball.vy -= 140;
        this._ball.vx += (Math.random() - 0.5) * 140;
        this._pulseLed("10G");
      }
    }
  }

  _handleKeyUp(e) {
    if (this._mode !== "playing") return;
    const code = e.code;
    const key = (e.key || "").toLowerCase();

    if (code === "ArrowLeft" || code === "ShiftLeft" || key === "a" || key === "z") {
      this._leftPressed = false;
    }
    if (code === "ArrowRight" || code === "ShiftRight" || key === "d" || key === "/") {
      this._rightPressed = false;
    }
  }

  _pulseLed(label) {
    const now = performance.now();
    for (let i = 0; i < this._leds.length; i++) {
      if (this._leds[i].def.label === label || this._leds[i].tag === label) {
        this._leds[i].boostUntil = now + 220;
      }
    }
  }

  _pulseAllLeds() {
    const now = performance.now();
    for (let i = 0; i < this._leds.length; i++) {
      this._leds[i].boostUntil = now + 260 + (i % 6) * 45;
    }
  }

  _updateReadouts() {
    if (this._topPre) {
      this._topPre.textContent = renderTopText(this._tick, this._mode === "playing", this._score);
    }
    if (this._psPre) {
      this._psPre.textContent = renderPsText(this._tick, this._mode === "playing", this._balls);
    }
  }

  _updateScorePanel() {
    updateScorePanel(this);
  }

  _awardPoints(basePoints, x, y, wordLabel, popupLabel) {
    const now = performance.now();
    if (now - this._lastHitTime < 1400) {
      this._combo = Math.min(5, this._combo + 1);
    } else {
      this._combo = 1;
    }
    this._lastHitTime = now;

    const pts = basePoints * this._combo;
    this._score += pts;
    this._hits += 1;
    if (this._score > this._highScore) {
      this._highScore = this._score;
      saveStorage(HIGH_SCORE_KEY, this._highScore);
    }

    const cleanWord = String(wordLabel || "hit").replace(/\s+/g, " ").slice(0, 14);
    this._hitLog.unshift({ word: cleanWord, pts: pts });
    if (this._hitLog.length > 5) this._hitLog.pop();

    this._updateScorePanel();

    this._floaters.push({
      x: x,
      y: y - 6,
      vy: -42,
      life: 1,
      text: popupLabel || ("+" + pts)
    });
  }

  _spawnParticles(x, y, count, color) {
    for (let i = 0; i < count; i++) {
      const a = Math.random() * Math.PI * 2;
      const sp = 55 + Math.random() * 190;
      this._particles.push({
        x: x,
        y: y,
        vx: Math.cos(a) * sp,
        vy: Math.sin(a) * sp,
        life: 1,
        size: 1.5 + Math.random() * 2.5,
        color: color || this._palette.gold
      });
    }
  }

  _stepLeds(now) {
    const reduced = prefersReducedMotion() && this._mode !== "playing";
    for (let i = 0; i < this._leds.length; i++) {
      const led = this._leds[i];
      const boosted = now < led.boostUntil;
      if (boosted) {
        led.el.classList.add("is-on", "is-boost");
        continue;
      }
      led.el.classList.remove("is-boost");
      if (led.def.steady || reduced) {
        led.el.classList.toggle("is-on", Boolean(led.def.steady));
        continue;
      }
      if (now >= led.nextToggle) {
        led.on = !led.on;
        led.el.classList.toggle("is-on", led.on);
        const base = led.def.period || 700;
        led.nextToggle = now + base * (0.35 + Math.random() * 1.25);
      }
    }
  }

  _loop(now) {
    this._rafId = window.requestAnimationFrame(this._onLoop);
    if (!this._enabled) return;

    const dt = Math.min(0.033, Math.max(0.001, (now - this._lastFrame) / 1000));
    this._lastFrame = now;

    this._stepLeds(now);
    stepPhysics(this, dt);
    drawStage(this);
  }
}
