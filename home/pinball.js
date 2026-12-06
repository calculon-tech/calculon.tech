// Desktop side-rack network switches, top/ps blades, articulated mechanical
// pinball arms, live text-bouncing pinball, and global leaderboard (<pinball-stage>).
(function () {
  "use strict";

  var MIN_DESKTOP_WIDTH = 1100;
  var SHRINK_SCALE = 0.72;
  var HIGH_SCORE_KEY = "calculon_pinball_highscore";
  var USERNAME_KEY = "calculon_pinball_username";
  var SUBMIT_OPT_KEY = "calculon_pinball_submit_opt";
  var NUDGE_COOKIE = "calculon_pb_nudged";

  function hasNudgeCookie() {
    try {
      return /(?:^|;\s*)calculon_pb_nudged=1(?:;|$)/.test(document.cookie || "");
    } catch (_) {
      return false;
    }
  }

  function setNudgeCookie() {
    try {
      document.cookie = NUDGE_COOKIE + "=1; Path=/; Max-Age=31536000; SameSite=Lax";
    } catch (_) {}
  }

  function prefersReducedMotion() {
    return Boolean(
      window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches
    );
  }

  function clamp(v, lo, hi) {
    return v < lo ? lo : v > hi ? hi : v;
  }

  function lerp(a, b, t) {
    return a + (b - a) * t;
  }

  function easeOutCubic(t) {
    var u = 1 - clamp(t, 0, 1);
    return 1 - u * u * u;
  }

  function padStart(str, len) {
    var s = String(str);
    while (s.length < len) s = " " + s;
    return s;
  }

  function padEnd(str, len) {
    var s = String(str);
    while (s.length < len) s = s + " ";
    return s;
  }

  function formatTime(date) {
    var h = String(date.getHours()).padStart(2, "0");
    var m = String(date.getMinutes()).padStart(2, "0");
    var s = String(date.getSeconds()).padStart(2, "0");
    return h + ":" + m + ":" + s;
  }

  function formatScore(n) {
    return String(Math.max(0, Math.floor(n))).padStart(6, "0");
  }

  function scoresApiUrl() {
    var host = (window.location && window.location.hostname) || "";
    if (/\.pages\.dev$/i.test(host)) {
      return "https://calculon.tech/home/api/scores";
    }
    return "/home/api/scores";
  }

  function loadStorage(key, fallback) {
    try {
      var v = window.localStorage.getItem(key);
      return v === null ? fallback : v;
    } catch (_) {
      return fallback;
    }
  }

  function saveStorage(key, val) {
    try {
      window.localStorage.setItem(key, String(val));
    } catch (_) {}
  }

  function loadHighScore() {
    var parsed = parseInt(loadStorage(HIGH_SCORE_KEY, "0"), 10);
    return Number.isFinite(parsed) && parsed > 0 ? parsed : 0;
  }

  var TOP_PROCS = [
    { pid: 1042, user: "calculon", baseCpu: 4.2, mem: 3.1, cmd: "calculond" },
    { pid: 819,  user: "www",      baseCpu: 2.1, mem: 4.8, cmd: "httpd" },
    { pid: 412,  user: "root",     baseCpu: 1.4, mem: 2.8, cmd: "switchd" },
    { pid: 1337, user: "guest",    baseCpu: 0.9, mem: 1.2, cmd: "pinballd" },
    { pid: 604,  user: "root",     baseCpu: 0.6, mem: 1.5, cmd: "netd" },
    { pid: 951,  user: "guest",    baseCpu: 0.5, mem: 2.2, cmd: "elm-runtime" },
    { pid: 211,  user: "root",     baseCpu: 0.2, mem: 0.4, cmd: "systemd-logd" },
    { pid: 508,  user: "root",     baseCpu: 0.1, mem: 0.3, cmd: "sshd" }
  ];

  var PS_PROCS = [
    { user: "root",     pid: 1,    cpu: 0.1, mem: 0.4, stat: "Ss",  cmd: "/sbin/init --amber" },
    { user: "root",     pid: 318,  cpu: 0.3, mem: 1.1, stat: "Ssl", cmd: "netd --if=eth0" },
    { user: "www",      pid: 819,  cpu: 2.1, mem: 4.8, stat: "Ssl", cmd: "httpd --port 443" },
    { user: "calculon", pid: 1042, cpu: 4.2, mem: 3.1, stat: "Sl",  cmd: "calculond --rack=01" },
    { user: "guest",    pid: 1337, cpu: 0.9, mem: 1.2, stat: "R+",  cmd: "pinballd --idle" },
    { user: "guest",    pid: 1409, cpu: 0.4, mem: 0.9, stat: "S",   cmd: "tty0 -shell /bin/elm" },
    { user: "root",     pid: 1520, cpu: 0.2, mem: 0.6, stat: "I<",  cmd: "[kworker/u8:2-arm]" },
    { user: "nobody",   pid: 1688, cpu: 0.1, mem: 0.3, stat: "S",   cmd: "switchd --ports=24" }
  ];

  function meterBar(ratio, width) {
    var filled = clamp(Math.round(ratio * width), 0, width);
    var out = "";
    for (var i = 0; i < width; i++) out += i < filled ? "|" : ".";
    return "[" + out + "]";
  }

  function renderTopText(tick, playing, score) {
    var now = new Date();
    var l1 = (0.14 + Math.abs(Math.sin(tick * 0.37)) * 0.28 + (playing ? 0.42 : 0)).toFixed(2);
    var l2 = (0.21 + Math.abs(Math.cos(tick * 0.19)) * 0.14 + (playing ? 0.18 : 0)).toFixed(2);
    var l3 = (0.18 + (playing ? 0.08 : 0)).toFixed(2);
    var us = (2.8 + Math.abs(Math.sin(tick * 0.6)) * 4.5 + (playing ? 9.4 : 0)).toFixed(1);
    var sy = (1.1 + Math.abs(Math.cos(tick * 0.45)) * 1.8 + (playing ? 2.1 : 0)).toFixed(1);
    var id = Math.max(10, 100 - parseFloat(us) - parseFloat(sy)).toFixed(1);
    var usedMem = Math.round(4182 + Math.sin(tick * 0.25) * 48 + (playing ? 128 : 0));

    var lines = [
      "top - " + formatTime(now) + " up 42d, load: " + l1 + ", " + l2 + ", " + l3,
      "Tasks:  94 total,   " + (playing ? "2" : "1") + " running,  92 sleeping",
      "%Cpu(s): " + padStart(us, 4) + " us, " + padStart(sy, 4) + " sy, " + padStart(id, 4) + " id",
      "MiB Mem: 16384 total, " + padStart(usedMem, 4) + " used",
      "",
      "  PID USER     %CPU %MEM COMMAND"
    ];

    for (var i = 0; i < TOP_PROCS.length; i++) {
      var p = TOP_PROCS[i];
      var jitter = Math.sin(tick * 0.8 + i * 1.7) * 0.6;
      var cpu = Math.max(0.1, p.baseCpu + jitter + (playing && p.cmd === "pinballd" ? 11.4 : 0));
      var cmd = p.cmd === "pinballd" && playing ? "pinballd :" + score : p.cmd;
      lines.push(
        padStart(p.pid, 5) + " " +
        padEnd(p.user, 8) + " " +
        padStart(cpu.toFixed(1), 4) + " " +
        padStart(p.mem.toFixed(1), 4) + " " +
        cmd
      );
    }

    return lines.join("\n");
  }

  function renderPsText(tick, playing, balls) {
    var cpuRatio = clamp(0.18 + Math.abs(Math.sin(tick * 0.41)) * 0.22 + (playing ? 0.34 : 0), 0.08, 0.96);
    var memRatio = clamp(0.32 + Math.sin(tick * 0.17) * 0.04 + (playing ? 0.08 : 0), 0.1, 0.9);
    var ioRatio  = clamp(0.10 + Math.abs(Math.cos(tick * 0.63)) * 0.18 + (playing ? 0.25 : 0), 0.05, 0.92);

    var lines = [
      "CPU " + meterBar(cpuRatio, 10) + " " + padStart(Math.round(cpuRatio * 100), 2) + "%",
      "MEM " + meterBar(memRatio, 10) + " " + padStart(Math.round(memRatio * 100), 2) + "%",
      "I/O " + meterBar(ioRatio, 10)  + " " + padStart(Math.round(ioRatio * 100), 2) + "%",
      "",
      "USER      PID %CPU STAT COMMAND"
    ];

    for (var i = 0; i < PS_PROCS.length; i++) {
      var p = PS_PROCS[i];
      var cpu = Math.max(0.1, p.cpu + Math.cos(tick * 0.7 + i * 1.3) * 0.3 + (playing && p.pid === 1337 ? 10.8 : 0));
      var cmd = p.cmd;
      if (p.pid === 1337 && playing) {
        cmd = "pinballd --balls=" + balls;
      }
      lines.push(
        padEnd(p.user, 8) + " " +
        padStart(p.pid, 4) + " " +
        padStart(cpu.toFixed(1), 4) + " " +
        padEnd(p.stat, 4) + " " +
        cmd
      );
    }

    return lines.join("\n");
  }

  function buildSwitchUnit(modelName, unitTag, portCount, sideName) {
    var unit = document.createElement("div");
    unit.className = "pb-rack-unit pb-switch";
    unit.setAttribute("aria-hidden", "true");

    var earL = document.createElement("span");
    earL.className = "pb-rack-ear pb-rack-ear--l";
    var earR = document.createElement("span");
    earR.className = "pb-rack-ear pb-rack-ear--r";

    var body = document.createElement("div");
    body.className = "pb-switch-body";

    var topRow = document.createElement("div");
    topRow.className = "pb-switch-top";
    topRow.innerHTML =
      '<span class="pb-switch-model">' + modelName + '</span>' +
      '<span class="pb-switch-u">' + unitTag + '</span>';

    var statusRow = document.createElement("div");
    statusRow.className = "pb-switch-status";
    var statusDefs = [
      { label: "PWR",  tone: "green", steady: true },
      { label: "SYS",  tone: "amber", steady: true },
      { label: "ACT",  tone: "gold",  period: 420 },
      { label: "10G",  tone: "green", period: 780 }
    ];
    var ledNodes = [];
    for (var s = 0; s < statusDefs.length; s++) {
      var st = document.createElement("span");
      st.className = "pb-sw-st";
      var dot = document.createElement("span");
      dot.className = "pb-led pb-led--" + statusDefs[s].tone + (statusDefs[s].steady ? " is-on" : "");
      var lbl = document.createElement("span");
      lbl.textContent = statusDefs[s].label;
      st.appendChild(dot);
      st.appendChild(lbl);
      statusRow.appendChild(st);
      ledNodes.push({
        el: dot,
        def: statusDefs[s],
        tag: sideName + "-" + statusDefs[s].label,
        nextToggle: 0,
        on: Boolean(statusDefs[s].steady),
        boostUntil: 0
      });
    }

    var portsGrid = document.createElement("div");
    portsGrid.className = "pb-switch-ports";
    for (var i = 0; i < portCount; i++) {
      var port = document.createElement("div");
      port.className = "pb-port";

      var leds = document.createElement("div");
      leds.className = "pb-port-leds";
      var linkLed = document.createElement("span");
      var isActivePort = (i % 5 !== 4);
      linkLed.className = "pb-led pb-led--tiny pb-led--green" + (isActivePort ? " is-on" : "");
      var actLed = document.createElement("span");
      actLed.className = "pb-led pb-led--tiny pb-led--amber";
      leds.appendChild(linkLed);
      leds.appendChild(actLed);

      var jack = document.createElement("div");
      jack.className = "pb-port-jack" + (isActivePort ? " is-plugged" : "");

      port.appendChild(leds);
      port.appendChild(jack);
      portsGrid.appendChild(port);

      if (isActivePort) {
        ledNodes.push({
          el: actLed,
          def: { label: "PORT", tone: "amber", period: 260 + ((i * 197) % 900) },
          tag: "PORT",
          nextToggle: 0,
          on: i % 2 === 0,
          boostUntil: 0
        });
      }
    }

    body.appendChild(topRow);
    body.appendChild(statusRow);
    body.appendChild(portsGrid);

    unit.appendChild(earL);
    unit.appendChild(body);
    unit.appendChild(earR);

    return { el: unit, leds: ledNodes };
  }

  function buildConsoleBlade(title, unitTag, extraClass) {
    var unit = document.createElement("div");
    unit.className = "pb-rack-unit pb-console-blade" + (extraClass ? " " + extraClass : "");
    unit.setAttribute("aria-hidden", "true");

    var earL = document.createElement("span");
    earL.className = "pb-rack-ear pb-rack-ear--l";
    var earR = document.createElement("span");
    earR.className = "pb-rack-ear pb-rack-ear--r";

    var body = document.createElement("div");
    body.className = "pb-blade-body";

    var hdr = document.createElement("div");
    hdr.className = "pb-blade-hdr";
    hdr.innerHTML =
      '<span class="pb-blade-title">' + title + '</span>' +
      '<span class="pb-switch-u">' + unitTag + '</span>';

    var pre = document.createElement("pre");
    pre.className = "pb-readout";

    body.appendChild(hdr);
    body.appendChild(pre);
    unit.appendChild(earL);
    unit.appendChild(body);
    unit.appendChild(earR);

    return { el: unit, pre: pre };
  }

  function segmentClosestPoint(px, py, ax, ay, bx, by) {
    var abx = bx - ax;
    var aby = by - ay;
    var lenSq = abx * abx + aby * aby;
    var t = lenSq > 0 ? ((px - ax) * abx + (py - ay) * aby) / lenSq : 0;
    t = clamp(t, 0, 1);
    return { x: ax + abx * t, y: ay + aby * t, t: t };
  }

  // 2-link planar inverse kinematics for mechanical arm elbow
  function solveElbow(bx, by, wx, wy, L1, L2, bendSign) {
    var dx = wx - bx;
    var dy = wy - by;
    var d = Math.hypot(dx, dy);
    var maxReach = Math.max(10, L1 + L2 - 2);
    if (d > maxReach) {
      L1 = L1 * (d / maxReach);
      L2 = L2 * (d / maxReach);
    }
    var minReach = Math.abs(L1 - L2) + 2;
    d = Math.max(d, minReach);
    var a = (L1 * L1 - L2 * L2 + d * d) / (2 * d);
    var hSq = Math.max(0, L1 * L1 - a * a);
    var h = Math.sqrt(hSq);
    var mx = bx + (a * dx) / d;
    var my = by + (a * dy) / d;
    return {
      x: mx - (h * dy * bendSign) / d,
      y: my + (h * dx * bendSign) / d
    };
  }

  if (window.customElements && !window.customElements.get("pinball-stage")) {
    class PinballStage extends HTMLElement {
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
        var leftWing = document.createElement("aside");
        leftWing.className = "pb-wing pb-wing--left";
        leftWing.setAttribute("aria-label", "Left server rack and pinball launch area");
        leftWing.setAttribute("title", "Click to play pinball");

        var leftSwitch = buildSwitchUnit("SW-01 · 10G-EDGE", "U01", 12, "L");
        var leftConsole = buildConsoleBlade("TOP · NODE-01", "U02–04", "pb-console-top");

        var leftPlayHint = document.createElement("div");
        leftPlayHint.className = "pb-rack-vent";
        leftPlayHint.innerHTML = '<span class="pb-vent-label">CLICK RACK TO PLAY PINBALL</span>';

        leftWing.appendChild(leftSwitch.el);
        leftWing.appendChild(leftConsole.el);
        leftWing.appendChild(leftPlayHint);

        // Right Rack Wing: 1U Network Switch + Persistent Scores/Leaderboard Box + ps Console Blade
        var rightWing = document.createElement("aside");
        rightWing.className = "pb-wing pb-wing--right";
        rightWing.setAttribute("aria-label", "Right server rack and pinball leaderboard");
        rightWing.setAttribute("title", "Click rack to play pinball");

        var rightSwitch = buildSwitchUnit("SW-02 · CORE-SFP", "U01", 12, "R");

        // Always-visible Scores & Leaderboard rack unit
        var scorePanel = document.createElement("section");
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

        var rightConsole = buildConsoleBlade("PS · DAEMONS", "U05–07", "pb-console-ps");

        rightWing.appendChild(rightSwitch.el);
        rightWing.appendChild(scorePanel);
        rightWing.appendChild(rightConsole.el);

        // Full-viewport canvas for mechanical arms, flippers, cabinet rails, ball, sparks, and word flashes
        var canvas = document.createElement("canvas");
        canvas.className = "pb-canvas";
        canvas.setAttribute("aria-hidden", "true");

        // Mobile peeking-paddle tap targets (barely peeking on left/right edges when idle)
        var peekLeft = document.createElement("button");
        peekLeft.type = "button";
        peekLeft.className = "pb-peek pb-peek--left";
        peekLeft.setAttribute("aria-label", "Open pinball menu");

        var peekRight = document.createElement("button");
        peekRight.type = "button";
        peekRight.className = "pb-peek pb-peek--right";
        peekRight.setAttribute("aria-label", "Open pinball menu");

        // Mobile multi-touch flipper zones (active only while playing on mobile)
        var touchLeft = document.createElement("div");
        touchLeft.className = "pb-touch-zone pb-touch-zone--left";
        touchLeft.hidden = true;
        touchLeft.setAttribute("aria-hidden", "true");

        var touchRight = document.createElement("div");
        touchRight.className = "pb-touch-zone pb-touch-zone--right";
        touchRight.hidden = true;
        touchRight.setAttribute("aria-hidden", "true");

        // Mobile compact top score bar (shown while playing on mobile)
        var mobileBar = document.createElement("div");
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
        var promptCard = document.createElement("div");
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
        var self = this;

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
          var btn = e.target && e.target.closest ? e.target.closest("[data-pb-action]") : null;
          if (!btn) return;
          e.stopPropagation();
          var action = btn.getAttribute("data-pb-action");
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
          var checked = Boolean(e.target && e.target.checked);
          self._submitOptIn = checked;
          saveStorage(SUBMIT_OPT_KEY, checked ? "true" : "false");
          if (checked) {
            self._dismissNudge();
          }
          if (self._sbOptIn) self._sbOptIn.checked = checked;
          if (self._mbOptIn) self._mbOptIn.checked = checked;
          if (self._sbForm) self._sbForm.hidden = !checked;
          if (self._mbForm) self._mbForm.hidden = !checked;
          var targetInput = self._isDesktop ? self._sbName : self._mbName;
          if (checked && targetInput && !targetInput.value) {
            targetInput.focus();
          }
        };
        if (this._sbOptIn) this._sbOptIn.addEventListener("change", this._onOptInChange);
        if (this._mbOptIn) this._mbOptIn.addEventListener("change", this._onOptInChange);

        this._onFormSubmit = function (e) {
          e.preventDefault();
          var inputEl = e.target === self._mbForm ? self._mbName : self._sbName;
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

        var viewport = document.getElementById("term-viewport");
        if (viewport) {
          viewport.addEventListener("scroll", this._onScroll, { passive: true });
        }

        var session = document.getElementById("term-session");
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
        if (this._promptCard) this._promptCard.removeEventListener("click", this._onActionClick);
        if (this._sbOptIn) this._sbOptIn.removeEventListener("change", this._onOptInChange);
        if (this._sbForm) this._sbForm.removeEventListener("submit", this._onFormSubmit);
        window.removeEventListener("resize", this._onResize);
        window.removeEventListener("keydown", this._onKeyDown, true);
        window.removeEventListener("keyup", this._onKeyUp, true);
        var viewport = document.getElementById("term-viewport");
        if (viewport) viewport.removeEventListener("scroll", this._onScroll);
        if (this._observer) {
          this._observer.disconnect();
          this._observer = null;
        }
      }

      _fetchLeaderboard() {
        var self = this;
        var url = scoresApiUrl();
        if (this._username) {
          url += "?name=" + encodeURIComponent(this._username);
        }
        if (!window.fetch) return;
        window.fetch(url, { headers: { accept: "application/json" } })
          .then(function (res) {
            if (!res.ok) throw new Error("HTTP " + res.status);
            return res.json();
          })
          .then(function (data) {
            self._globalBoard = Array.isArray(data.top) ? data.top : [];
            self._globalTotal = Number.isFinite(data.total) ? data.total : self._globalBoard.length;
            self._globalYou = data.you || null;
            if (self._globalYou && self._globalYou.score > self._highScore) {
              self._highScore = self._globalYou.score;
              saveStorage(HIGH_SCORE_KEY, self._highScore);
            }
            self._updateScorePanel();
          })
          .catch(function () {
            self._globalBoard = [];
            self._updateScorePanel();
          });
      }

      _submitScore(fromUserAction) {
        var self = this;
        var rawName = this._sbName ? this._sbName.value.trim() : this._username.trim();
        var best = Math.max(this._highScore, this._score);

        if (!rawName) {
          if (fromUserAction) this._setBoardStatus("Enter a username (max 12 chars).", true);
          return;
        }
        if (rawName.length > 12 || !/^[A-Za-z0-9 _.-]{1,12}$/.test(rawName)) {
          if (fromUserAction) this._setBoardStatus("Use 1–12 letters, numbers, or _ . -", true);
          return;
        }
        if (best < 1) {
          if (fromUserAction) this._setBoardStatus("Play a round to set a score first!", true);
          return;
        }

        this._username = rawName;
        saveStorage(USERNAME_KEY, rawName);
        if (this._sbSubmit) this._sbSubmit.disabled = true;
        if (this._mbSubmit) this._mbSubmit.disabled = true;
        this._setBoardStatus("Submitting...", false);

        window.fetch(scoresApiUrl(), {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: JSON.stringify({ name: rawName, score: best })
        })
          .then(function (res) {
            return res.json().then(function (data) {
              if (!res.ok) throw new Error((data && data.error) || ("HTTP " + res.status));
              return data;
            });
          })
          .then(function (data) {
            self._globalBoard = Array.isArray(data.top) ? data.top : self._globalBoard;
            self._globalTotal = Number.isFinite(data.total) ? data.total : self._globalBoard.length;
            self._globalYou = data.you || self._globalYou;
            var rankText = self._globalYou ? ("Ranked #" + self._globalYou.rank) : "Saved!";
            self._setBoardStatus(rankText + " on leaderboard", false);
            self._updateScorePanel();
          })
          .catch(function (err) {
            self._setBoardStatus(err && err.message ? err.message : "Could not reach leaderboard", true);
          })
          .finally(function () {
            if (self._sbSubmit) self._sbSubmit.disabled = false;
            if (self._mbSubmit) self._mbSubmit.disabled = false;
          });
      }

      _setBoardStatus(msg, isErr) {
        this._boardStatus = msg || "";
        var nodes = [this._sbStatus, this._mbStatus];
        for (var i = 0; i < nodes.length; i++) {
          if (!nodes[i]) continue;
          nodes[i].textContent = this._boardStatus;
          nodes[i].hidden = !this._boardStatus;
          nodes[i].classList.toggle("is-err", Boolean(isErr));
        }
      }

      _triggerLeaderboardNudge() {
        this._nudged = true;
        setNudgeCookie();
        if (this._sbNudge) this._sbNudge.hidden = false;
        if (this._mbNudge) this._mbNudge.hidden = false;
        this._pulseLed("ACT");
      }

      _dismissNudge() {
        this._nudged = true;
        setNudgeCookie();
        if (this._sbNudge) this._sbNudge.hidden = true;
        if (this._mbNudge) this._mbNudge.hidden = true;
      }

      _startTimers() {
        var self = this;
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
        var host = document.getElementById("term-viewport") || document.documentElement;
        var cs = window.getComputedStyle(host);
        var get = function (name, fallback) {
          var v = cs.getPropertyValue(name);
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
        var w = window.innerWidth;
        var h = window.innerHeight;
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

        var statusbar = document.getElementById("tui-statusbar");
        var statusH = statusbar ? statusbar.getBoundingClientRect().height : 36;
        var playing = this._mode === "playing";

        var tableLeft, tableRight, tableTop, tableBottom;
        var idleWingW = 0;
        var leftWingW = 0;
        var rightWingW = 0;

        if (this._isDesktop) {
          var baseTermW = Math.min(820, w - 240);
          var shrunkTermW = Math.round(baseTermW * SHRINK_SCALE);
          var tableW = clamp(shrunkTermW + 52, 540, Math.min(680, w - 420));
          tableLeft = Math.round((w - tableW) / 2);
          tableRight = tableLeft + tableW;
          tableTop = 14;
          tableBottom = Math.round(h - statusH - 12);

          idleWingW = Math.max(0, Math.floor((w - baseTermW) / 2 - 10));
          var playLeftW = Math.max(0, Math.floor(tableLeft - 12));
          var playRightW = Math.max(0, Math.floor(w - tableRight - 12));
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

        var dpr = Math.min(window.devicePixelRatio || 1, 2);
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
        var pf = this._playfield;
        var w = pf.width;
        var tl = pf.tableLeft;
        var tr = pf.tableRight;
        var tt = pf.tableTop;
        var tb = pf.tableBottom;
        var centerX = (tl + tr) / 2;
        var tableW = tr - tl;

        var flipperLen, drainHalfGap, deployedY, parkedLen, parkedY, parkedLeftX, parkedRightX;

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

        var deployedLeftX = centerX - drainHalfGap;
        var deployedRightX = centerX + drainHalfGap;

        var prevAngles = this._flippers.map(function (f) { return f.angle; });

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

        var corner = this._isDesktop ? 62 : 42;
        var chuteDrop = this._isDesktop ? 82 : 66;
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
        var pf = this._playfield;
        if (this._promptCard) {
          if (this._isDesktop) {
            var margin = 16;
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
        var showMobilePlay = !this._isDesktop && this._mode === "playing";
        var showMobilePeek = !this._isDesktop && this._mode === "idle";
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

        var copy = this._promptCard.querySelector("[data-pb-copy]");
        var stats = this._promptCard.querySelector("[data-pb-stats]");
        var startBtn = this._promptCard.querySelector('[data-pb-action="start"]');
        if (copy) copy.textContent = "Bounce the ball off the text on screen. Hit the mascot for +100 bonus.";
        if (stats) stats.hidden = true;
        if (startBtn) startBtn.innerHTML = "&#9654; Start Pinball";

        this._promptCard.hidden = false;
        this.classList.add("is-prompt");
        this.classList.remove("is-playing");

        var input = document.getElementById("term-input");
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

        var copy = this._promptCard.querySelector("[data-pb-copy]");
        var stats = this._promptCard.querySelector("[data-pb-stats]");
        var startBtn = this._promptCard.querySelector('[data-pb-action="start"]');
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
        var self = this;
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

        var input = document.getElementById("term-input");
        if (input && document.activeElement === input) input.blur();

        this._handleResize();
        this._updateScorePanel();
        this._updateReadouts();
        this._pulseAllLeds();

        // Wait for the mechanical arms + terminal CSS shrink animation to settle
        if (this._launchDelayTimer) clearTimeout(this._launchDelayTimer);
        var delay = prefersReducedMotion() ? 20 : 380;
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
        var pf = this._playfield;
        var launchFromRight = this._balls % 2 === 1;
        var x = launchFromRight ? pf.tableRight - 22 : pf.tableLeft + 22;
        var y = pf.tableBottom - 140;
        var vx = launchFromRight ? -(190 + Math.random() * 110) : (190 + Math.random() * 110);
        var vy = -(760 + Math.random() * 140);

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
        var self = this;
        if (this._scanTimer) clearTimeout(this._scanTimer);
        this._scanTimer = setTimeout(function () {
          self._scanTimer = 0;
          if (self._mode === "playing") self._scanTextTargets();
        }, 90);
      }

      _scanTextTargets() {
        var root = document.getElementById("term-session");
        if (!root) {
          this._targets = [];
          this._mascotBumper = null;
          return;
        }

        var pf = this._playfield;
        var minY = pf.tableTop + 6;
        var maxY = pf.tableBottom - 108;
        var targets = [];
        var maxTargets = 320;

        var mascot = root.querySelector("mascot-avatar");
        if (mascot) {
          var mr = mascot.getBoundingClientRect();
          if (mr.width > 10 && mr.bottom > minY && mr.top < maxY) {
            this._mascotBumper = {
              x: mr.left + mr.width / 2,
              y: mr.top + mr.height / 2,
              r: Math.min(mr.width, mr.height) * 0.46,
              el: mascot,
              hitFlash: 0
            };
          } else {
            this._mascotBumper = null;
          }
        } else {
          this._mascotBumper = null;
        }

        var walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null, false);
        var range = document.createRange();
        var node;

        while ((node = walker.nextNode()) && targets.length < maxTargets) {
          var text = node.nodeValue;
          if (!text || !/\S/.test(text)) continue;

          var parent = node.parentElement;
          if (!parent || parent.offsetParent === null) continue;
          var pRect = parent.getBoundingClientRect();
          if (pRect.width < 2 || pRect.height < 2 || pRect.bottom < minY || pRect.top > maxY) {
            continue;
          }

          var regex = /\S+/g;
          var match;
          while ((match = regex.exec(text)) !== null && targets.length < maxTargets) {
            try {
              range.setStart(node, match.index);
              range.setEnd(node, match.index + match[0].length);
              var rect = range.getBoundingClientRect();
              if (
                rect.width >= 3 &&
                rect.height >= 5 &&
                rect.bottom >= minY &&
                rect.top <= maxY &&
                rect.left >= pf.tableLeft &&
                rect.right <= pf.tableRight
              ) {
                targets.push({
                  x: rect.left - 1,
                  y: rect.top - 1,
                  w: rect.width + 2,
                  h: rect.height + 2,
                  word: match[0],
                  hitFlash: 0,
                  cooldown: 0
                });
              }
            } catch (_) {}
          }
        }

        this._targets = targets;
      }

      _handleKeyDown(e) {
        if (!this._enabled || this._mode === "idle") return;

        // Never hijack typing inside the leaderboard username input
        var t = e.target;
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

        var code = e.code;
        var key = (e.key || "").toLowerCase();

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
        var code = e.code;
        var key = (e.key || "").toLowerCase();

        if (code === "ArrowLeft" || code === "ShiftLeft" || key === "a" || key === "z") {
          this._leftPressed = false;
        }
        if (code === "ArrowRight" || code === "ShiftRight" || key === "d" || key === "/") {
          this._rightPressed = false;
        }
      }

      _pulseLed(label) {
        var now = performance.now();
        for (var i = 0; i < this._leds.length; i++) {
          if (this._leds[i].def.label === label || this._leds[i].tag === label) {
            this._leds[i].boostUntil = now + 220;
          }
        }
      }

      _pulseAllLeds() {
        var now = performance.now();
        for (var i = 0; i < this._leds.length; i++) {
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
        var playing = this._mode === "playing";
        var best = Math.max(this._highScore, this._score);

        if (this._sbLive) this._sbLive.hidden = !playing;
        if (this._sbQuit) this._sbQuit.hidden = !playing;
        if (this._sbScore) this._sbScore.textContent = formatScore(this._score);
        if (this._sbBalls) this._sbBalls.textContent = String(this._balls);
        if (this._sbCombo) this._sbCombo.textContent = this._combo + "x";
        if (this._sbHits) this._sbHits.textContent = String(this._hits);
        if (this._sbBest) this._sbBest.textContent = formatScore(best);

        if (this._mbScore) this._mbScore.textContent = formatScore(this._score);
        if (this._mbBalls) this._mbBalls.textContent = String(this._balls);
        if (this._mbCombo) this._mbCombo.textContent = this._combo + "x";
        if (this._mbBest) this._mbBest.textContent = formatScore(best);

        var rankStr = this._globalYou ? ("#" + this._globalYou.rank) : "--";
        if (this._sbLiveRank) this._sbLiveRank.textContent = rankStr;

        if (this._sbYouRank) {
          if (this._globalYou) {
            this._sbYouRank.textContent =
              "Global rank #" + this._globalYou.rank +
              (this._globalTotal > 0 ? " of " + this._globalTotal : "") +
              " (" + this._globalYou.name + ")";
          } else if (best > 0) {
            this._sbYouRank.textContent = "Local best · not on leaderboard yet";
          } else {
            this._sbYouRank.textContent = "Click either rack to play";
          }
        }

        if (this._sbLog) {
          this._sbLog.innerHTML = "";
          for (var i = 0; i < Math.min(3, this._hitLog.length); i++) {
            var entry = this._hitLog[i];
            var li = document.createElement("li");
            var wSpan = document.createElement("span");
            wSpan.className = "pb-sb-word";
            wSpan.textContent = entry.word;
            var pSpan = document.createElement("span");
            pSpan.className = "pb-sb-pts";
            pSpan.textContent = "+" + entry.pts;
            li.appendChild(wSpan);
            li.appendChild(pSpan);
            this._sbLog.appendChild(li);
          }
        }

        if (this._sbTotal) {
          this._sbTotal.textContent = this._globalTotal > 0 ? (this._globalTotal + " players") : "";
        }

        var boards = [
          { el: this._sbBoard, limit: playing ? 5 : 7 },
          { el: this._mbBoard, limit: 5 }
        ];
        var myLower = this._username ? this._username.toLowerCase() : "";
        for (var bi = 0; bi < boards.length; bi++) {
          var boardEl = boards[bi].el;
          if (!boardEl) continue;
          boardEl.innerHTML = "";
          if (this._globalBoard.length === 0) {
            var empty = document.createElement("li");
            empty.className = "pb-sb-empty";
            empty.textContent = "No global scores yet. Be #1!";
            boardEl.appendChild(empty);
          } else {
            for (var r = 0; r < Math.min(boards[bi].limit, this._globalBoard.length); r++) {
              var row = this._globalBoard[r];
              var item = document.createElement("li");
              if (myLower && row.name.toLowerCase() === myLower) {
                item.className = "is-you";
              }
              var rk = document.createElement("span");
              rk.className = "pb-lb-rank";
              rk.textContent = "#" + row.rank;
              var nm = document.createElement("span");
              nm.className = "pb-lb-name";
              nm.textContent = row.name;
              var sc = document.createElement("span");
              sc.className = "pb-lb-score";
              sc.textContent = formatScore(row.score);
              item.appendChild(rk);
              item.appendChild(nm);
              item.appendChild(sc);
              boardEl.appendChild(item);
            }
          }
        }
      }

      _awardPoints(basePoints, x, y, wordLabel, popupLabel) {
        var now = performance.now();
        if (now - this._lastHitTime < 1400) {
          this._combo = Math.min(5, this._combo + 1);
        } else {
          this._combo = 1;
        }
        this._lastHitTime = now;

        var pts = basePoints * this._combo;
        this._score += pts;
        this._hits += 1;
        if (this._score > this._highScore) {
          this._highScore = this._score;
          saveStorage(HIGH_SCORE_KEY, this._highScore);
        }

        var cleanWord = String(wordLabel || "hit").replace(/\s+/g, " ").slice(0, 14);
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
        for (var i = 0; i < count; i++) {
          var a = Math.random() * Math.PI * 2;
          var sp = 55 + Math.random() * 190;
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
        var reduced = prefersReducedMotion() && this._mode !== "playing";
        for (var i = 0; i < this._leds.length; i++) {
          var led = this._leds[i];
          var boosted = now < led.boostUntil;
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
            var base = led.def.period || 700;
            led.nextToggle = now + base * (0.35 + Math.random() * 1.25);
          }
        }
      }

      _stepPhysics(dt) {
        // Animate mechanical arm deployment smoothly between 0 and 1
        if (prefersReducedMotion()) {
          this._deploy = this._deployTarget;
        } else {
          var rate = 1 / 0.36;
          if (this._deploy < this._deployTarget) {
            this._deploy = Math.min(this._deployTarget, this._deploy + dt * rate);
          } else if (this._deploy > this._deployTarget) {
            this._deploy = Math.max(this._deployTarget, this._deploy - dt * rate);
          }
        }

        var eased = easeOutCubic(this._deploy);
        for (var k = 0; k < this._flippers.length; k++) {
          var flObj = this._flippers[k];
          flObj.x = lerp(flObj.parkedX, flObj.deployedX, eased);
          flObj.y = lerp(flObj.parkedY, flObj.deployedY, eased);
          flObj.length = lerp(flObj.parkedLen, flObj.deployedLen, eased);
        }

        var substeps = 4;
        var sdt = dt / substeps;
        var pf = this._playfield;
        var playing = this._mode === "playing";

        if (playing) {
          this._playSeconds += dt;
          if (this._playSeconds >= 30 && !this._nudged && !this._submitOptIn && !this._globalYou) {
            this._triggerLeaderboardNudge();
          }
        }

        for (var s = 0; s < substeps; s++) {
          for (var i = 0; i < this._flippers.length; i++) {
            var f = this._flippers[i];
            var pressed = playing && (f.side === "left" ? this._leftPressed : this._rightPressed);
            var target = pressed ? f.activeAngle : f.restAngle;
            var diff = target - f.angle;
            var speed = pressed ? 24 : 13;
            var step = clamp(diff, -speed * sdt, speed * sdt);
            var prev = f.angle;
            f.angle += step;
            f.omega = (f.angle - prev) / sdt;
          }

          if (!playing) continue;

          if (!this._ball) {
            if (this._relaunchTimer > 0) {
              this._relaunchTimer -= sdt;
              if (this._relaunchTimer <= 0 && this._balls > 0) {
                this._launchBall();
              }
            }
            continue;
          }

          var b = this._ball;
          b.vy += 760 * sdt;
          b.vx *= Math.pow(0.996, sdt * 60);
          b.vy *= Math.pow(0.998, sdt * 60);

          b.x += b.vx * sdt;
          b.y += b.vy * sdt;

          // Center pinball cabinet walls
          if (b.x - b.r < pf.tableLeft) {
            b.x = pf.tableLeft + b.r;
            b.vx = Math.abs(b.vx) * 0.88;
            this._pulseLed("PORT");
          } else if (b.x + b.r > pf.tableRight) {
            b.x = pf.tableRight - b.r;
            b.vx = -Math.abs(b.vx) * 0.88;
            this._pulseLed("PORT");
          }
          if (b.y - b.r < pf.tableTop) {
            b.y = pf.tableTop + b.r;
            b.vy = Math.abs(b.vy) * 0.88;
            this._pulseLed("10G");
          }

          // Cabinet guide rails & slingshots
          for (var rIdx = 0; rIdx < this._rails.length; rIdx++) {
            var rail = this._rails[rIdx];
            var cp = segmentClosestPoint(b.x, b.y, rail.ax, rail.ay, rail.bx, rail.by);
            var dx = b.x - cp.x;
            var dy = b.y - cp.y;
            var dist = Math.hypot(dx, dy);
            var minDist = b.r + 3;
            if (dist < minDist && dist > 0.0001) {
              var nx = dx / dist;
              var ny = dy / dist;
              b.x = cp.x + nx * minDist;
              b.y = cp.y + ny * minDist;
              var vn = b.vx * nx + b.vy * ny;
              if (vn < 0) {
                var restitution = rIdx >= 4 ? 1.98 : 1.82;
                b.vx -= restitution * vn * nx;
                b.vy -= restitution * vn * ny;
                if (rIdx >= 4) {
                  this._spawnParticles(cp.x, cp.y, 5, this._palette.goldBright);
                  this._pulseLed("ACT");
                }
              }
            }
          }

          // Flipper collisions
          for (var fIdx = 0; fIdx < this._flippers.length; fIdx++) {
            var fl = this._flippers[fIdx];
            var tipX = fl.x + Math.cos(fl.angle) * fl.length;
            var tipY = fl.y + Math.sin(fl.angle) * fl.length;
            var fcp = segmentClosestPoint(b.x, b.y, fl.x, fl.y, tipX, tipY);
            var fdx = b.x - fcp.x;
            var fdy = b.y - fcp.y;
            var fdist = Math.hypot(fdx, fdy);
            var fMin = b.r + fl.radius;
            if (fdist < fMin && fdist > 0.0001) {
              var fnx = fdx / fdist;
              var fny = fdy / fdist;
              b.x = fcp.x + fnx * fMin;
              b.y = fcp.y + fny * fMin;

              var rx = fcp.x - fl.x;
              var ry = fcp.y - fl.y;
              var fvx = -fl.omega * ry;
              var fvy = fl.omega * rx;

              var relVx = b.vx - fvx;
              var relVy = b.vy - fvy;
              var relVn = relVx * fnx + relVy * fny;

              if (relVn < 0) {
                var boost = Math.abs(fl.omega) > 2 ? 1.18 : 0.82;
                b.vx -= (1 + boost) * relVn * fnx;
                b.vy -= (1 + boost) * relVn * fny;
                if (Math.abs(fl.omega) > 2) {
                  b.vx += fvx * 0.55;
                  b.vy += fvy * 0.55 - 125;
                  this._spawnParticles(fcp.x, fcp.y, 7, this._palette.goldBright);
                  this._pulseLed("ACT");
                }
              }
            }
          }

          // Mascot bumper collision
          if (this._mascotBumper) {
            var mb = this._mascotBumper;
            var mdx = b.x - mb.x;
            var mdy = b.y - mb.y;
            var mdist = Math.hypot(mdx, mdy);
            var mMin = b.r + mb.r;
            if (mdist < mMin && mdist > 0.0001) {
              var mnx = mdx / mdist;
              var mny = mdy / mdist;
              b.x = mb.x + mnx * mMin;
              b.y = mb.y + mny * mMin;
              var speedOut = Math.max(540, Math.hypot(b.vx, b.vy) * 1.15);
              b.vx = mnx * speedOut;
              b.vy = mny * speedOut;
              mb.hitFlash = 1;
              this._awardPoints(100, mb.x, mb.y - mb.r, "MASCOT", "MASCOT +" + (100 * this._combo));
              this._spawnParticles(b.x, b.y, 16, this._palette.goldBright);
              this._pulseAllLeds();
              if (mb.el && typeof mb.el._triggerWink === "function") {
                mb.el._triggerWink();
              }
            }
          }

          // Live text-word AABB collisions
          for (var tIdx = 0; tIdx < this._targets.length; tIdx++) {
            var tg = this._targets[tIdx];
            if (tg.cooldown > 0) continue;

            var cx = clamp(b.x, tg.x, tg.x + tg.w);
            var cy = clamp(b.y, tg.y, tg.y + tg.h);
            var tdx = b.x - cx;
            var tdy = b.y - cy;
            var tdistSq = tdx * tdx + tdy * tdy;

            if (tdistSq < b.r * b.r) {
              var tnx, tny;
              if (tdistSq > 0.0001) {
                var tdist = Math.sqrt(tdistSq);
                tnx = tdx / tdist;
                tny = tdy / tdist;
                b.x = cx + tnx * b.r;
                b.y = cy + tny * b.r;
              } else {
                var dl = Math.abs(b.x - tg.x);
                var dr = Math.abs(tg.x + tg.w - b.x);
                var dt2 = Math.abs(b.y - tg.y);
                var db = Math.abs(tg.y + tg.h - b.y);
                var m = Math.min(dl, dr, dt2, db);
                if (m === dt2) { tnx = 0; tny = -1; b.y = tg.y - b.r; }
                else if (m === db) { tnx = 0; tny = 1; b.y = tg.y + tg.h + b.r; }
                else if (m === dl) { tnx = -1; tny = 0; b.x = tg.x - b.r; }
                else { tnx = 1; tny = 0; b.x = tg.x + tg.w + b.r; }
              }

              var tvn = b.vx * tnx + b.vy * tny;
              if (tvn < 0) {
                b.vx -= 2.02 * tvn * tnx;
                b.vy -= 2.02 * tvn * tny;
                b.vx += (Math.random() - 0.5) * 75;
                var curSpeed = Math.hypot(b.vx, b.vy);
                if (curSpeed < 300) {
                  var scale = 300 / Math.max(curSpeed, 1);
                  b.vx *= scale;
                  b.vy *= scale;
                }
              }

              tg.hitFlash = 1;
              tg.cooldown = 0.14;
              this._awardPoints(10, cx, cy, tg.word);
              this._spawnParticles(cx, cy, 6, this._palette.gold);
              this._pulseLed("PORT");
              break;
            }
          }

          var spd = Math.hypot(b.vx, b.vy);
          if (spd > 1160) {
            var cap = 1160 / spd;
            b.vx *= cap;
            b.vy *= cap;
          }

          if (b.y - b.r > pf.tableBottom + 18) {
            this._ball = null;
            this._balls -= 1;
            this._combo = 1;
            this._updateScorePanel();
            this._updateReadouts();
            if (this._balls <= 0) {
              this._showGameOver();
            } else {
              this._relaunchTimer = 0.65;
            }
          }
        }

        if (this._ball) {
          this._ball.trail.push({ x: this._ball.x, y: this._ball.y });
          if (this._ball.trail.length > 10) this._ball.trail.shift();

          if (Math.hypot(this._ball.vx, this._ball.vy) < 42) {
            this._stuckTimer += dt;
            if (this._stuckTimer > 0.55) {
              this._ball.vx += (Math.random() > 0.5 ? 1 : -1) * 190;
              this._ball.vy -= 220;
              this._stuckTimer = 0;
            }
          } else {
            this._stuckTimer = 0;
          }
        }

        for (var j = 0; j < this._targets.length; j++) {
          if (this._targets[j].hitFlash > 0) {
            this._targets[j].hitFlash = Math.max(0, this._targets[j].hitFlash - dt * 2.6);
          }
          if (this._targets[j].cooldown > 0) {
            this._targets[j].cooldown = Math.max(0, this._targets[j].cooldown - dt);
          }
        }

        if (this._mascotBumper && this._mascotBumper.hitFlash > 0) {
          this._mascotBumper.hitFlash = Math.max(0, this._mascotBumper.hitFlash - dt * 2.5);
        }

        for (var p = this._particles.length - 1; p >= 0; p--) {
          var pt = this._particles[p];
          pt.x += pt.vx * dt;
          pt.y += pt.vy * dt;
          pt.vy += 320 * dt;
          pt.life -= dt * 2.4;
          if (pt.life <= 0) this._particles.splice(p, 1);
        }

        for (var flt = this._floaters.length - 1; flt >= 0; flt--) {
          var fObj = this._floaters[flt];
          fObj.y += fObj.vy * dt;
          fObj.life -= dt * 1.6;
          if (fObj.life <= 0) this._floaters.splice(flt, 1);
        }
      }

      _drawMechanicalArm(ctx, fl, pal, deployAlpha) {
        var isLeft = fl.side === "left";
        var dir = isLeft ? 1 : -1;
        var bx = fl.baseX + dir * 10;
        var by = fl.baseY;
        var wx = fl.x;
        var wy = fl.y;

        // Solve 2-link IK elbow bending upward/outward naturally
        var reach = Math.hypot(fl.deployedX - bx, fl.deployedY - by);
        var L1 = Math.max(70, reach * 0.56);
        var L2 = Math.max(66, reach * 0.54);
        var elbow = solveElbow(bx, by, wx, wy, L1, L2, isLeft ? 1 : -1);

        ctx.save();
        ctx.globalAlpha = 0.88 + deployAlpha * 0.12;
        ctx.lineCap = "round";
        ctx.lineJoin = "round";

        // 1. Wall-mounted servo bracket bolted to outer rack edge
        var plateW = 16;
        var plateH = 44;
        var plateX = isLeft ? 0 : fl.baseX - plateW;
        ctx.fillStyle = pal.paneHeader;
        ctx.strokeStyle = pal.borderStrong;
        ctx.lineWidth = 1.5;
        ctx.fillRect(plateX, by - plateH / 2, plateW, plateH);
        ctx.strokeRect(plateX, by - plateH / 2, plateW, plateH);

        // Mounting bolts
        ctx.fillStyle = pal.inkSubtle;
        ctx.beginPath();
        ctx.arc(plateX + plateW / 2, by - 14, 2, 0, Math.PI * 2);
        ctx.arc(plateX + plateW / 2, by + 14, 2, 0, Math.PI * 2);
        ctx.fill();

        // 2. Upper arm beam (base -> elbow)
        ctx.strokeStyle = pal.inkMuted;
        ctx.lineWidth = 11;
        ctx.beginPath();
        ctx.moveTo(bx, by);
        ctx.lineTo(elbow.x, elbow.y);
        ctx.stroke();

        ctx.strokeStyle = pal.borderStrong;
        ctx.lineWidth = 6.5;
        ctx.beginPath();
        ctx.moveTo(bx, by);
        ctx.lineTo(elbow.x, elbow.y);
        ctx.stroke();

        // Hydraulic line accent on upper arm
        ctx.strokeStyle = pal.gold;
        ctx.lineWidth = 1.6;
        ctx.beginPath();
        ctx.moveTo(bx, by - 2);
        ctx.lineTo(elbow.x, elbow.y - 2);
        ctx.stroke();

        // 3. Forearm strut (elbow -> flipper pivot wrist)
        ctx.strokeStyle = pal.inkMuted;
        ctx.lineWidth = 9;
        ctx.beginPath();
        ctx.moveTo(elbow.x, elbow.y);
        ctx.lineTo(wx, wy);
        ctx.stroke();

        ctx.strokeStyle = pal.surface;
        ctx.lineWidth = 4.5;
        ctx.beginPath();
        ctx.moveTo(elbow.x, elbow.y);
        ctx.lineTo(wx, wy);
        ctx.stroke();

        ctx.strokeStyle = pal.gold;
        ctx.lineWidth = 1.4;
        ctx.beginPath();
        ctx.moveTo(elbow.x, elbow.y);
        ctx.lineTo(wx, wy);
        ctx.stroke();

        // 4. Shoulder & elbow joint pins
        var joints = [
          { x: bx, y: by, r: 6.5 },
          { x: elbow.x, y: elbow.y, r: 6 }
        ];
        for (var j = 0; j < joints.length; j++) {
          ctx.fillStyle = pal.surface;
          ctx.strokeStyle = pal.inkMuted;
          ctx.lineWidth = 2;
          ctx.beginPath();
          ctx.arc(joints[j].x, joints[j].y, joints[j].r, 0, Math.PI * 2);
          ctx.fill();
          ctx.stroke();

          ctx.fillStyle = pal.gold;
          ctx.beginPath();
          ctx.arc(joints[j].x, joints[j].y, 2.4, 0, Math.PI * 2);
          ctx.fill();
        }

        ctx.restore();
      }

      _drawFlipper(ctx, fl, pal, alpha) {
        var tipX = fl.x + Math.cos(fl.angle) * fl.length;
        var tipY = fl.y + Math.sin(fl.angle) * fl.length;

        ctx.save();
        ctx.globalAlpha = alpha;
        ctx.lineCap = "round";

        // Outer rubber bumper body
        ctx.strokeStyle = pal.inkMuted;
        ctx.lineWidth = fl.radius * 2 + 2;
        ctx.beginPath();
        ctx.moveTo(fl.x, fl.y);
        ctx.lineTo(tipX, tipY);
        ctx.stroke();

        // Warm amber/gold paddle core
        ctx.strokeStyle = pal.gold;
        ctx.lineWidth = fl.radius * 2 - 3;
        ctx.beginPath();
        ctx.moveTo(fl.x, fl.y);
        ctx.lineTo(tipX, tipY);
        ctx.stroke();

        // Specular highlight stripe
        ctx.strokeStyle = pal.goldBright;
        ctx.lineWidth = 2;
        ctx.beginPath();
        ctx.moveTo(fl.x, fl.y - 1);
        ctx.lineTo(tipX, tipY - 1);
        ctx.stroke();

        // Wrist servo / pivot cap
        ctx.fillStyle = pal.surface;
        ctx.strokeStyle = pal.ink;
        ctx.lineWidth = 2;
        ctx.beginPath();
        ctx.arc(fl.x, fl.y, fl.radius * 0.78, 0, Math.PI * 2);
        ctx.fill();
        ctx.stroke();

        ctx.restore();
      }

      _draw() {
        var ctx = this._ctx;
        var pf = this._playfield;
        var pal = this._palette;
        if (!ctx || !pal) return;

        ctx.clearRect(0, 0, pf.width, pf.height);
        var deployAlpha = easeOutCubic(this._deploy);

        // 1. Center pinball cabinet frame + guide rails (fades in smoothly as arms deploy!)
        if (deployAlpha > 0.02) {
          var corner = this._isDesktop ? 62 : 42;
          ctx.save();
          ctx.strokeStyle = pal.borderStrong;
          ctx.lineWidth = 2.5;
          ctx.globalAlpha = deployAlpha * 0.85;
          ctx.beginPath();
          ctx.moveTo(pf.tableLeft, pf.tableBottom);
          ctx.lineTo(pf.tableLeft, pf.tableTop + corner);
          ctx.lineTo(pf.tableLeft + corner, pf.tableTop);
          ctx.lineTo(pf.tableRight - corner, pf.tableTop);
          ctx.lineTo(pf.tableRight, pf.tableTop + corner);
          ctx.lineTo(pf.tableRight, pf.tableBottom);
          ctx.stroke();

          ctx.strokeStyle = pal.gold;
          ctx.lineWidth = 1;
          ctx.globalAlpha = deployAlpha * 0.55;
          ctx.stroke();

          // Cabinet guide rails & slingshots
          ctx.lineCap = "round";
          for (var rIdx = 0; rIdx < this._rails.length; rIdx++) {
            var rail = this._rails[rIdx];
            ctx.globalAlpha = deployAlpha * 0.82;
            ctx.strokeStyle = pal.borderStrong;
            ctx.lineWidth = 4;
            ctx.beginPath();
            ctx.moveTo(rail.ax, rail.ay);
            ctx.lineTo(rail.bx, rail.by);
            ctx.stroke();

            ctx.strokeStyle = pal.gold;
            ctx.lineWidth = 1.3;
            ctx.beginPath();
            ctx.moveTo(rail.ax, rail.ay);
            ctx.lineTo(rail.bx, rail.by);
            ctx.stroke();
          }
          ctx.restore();
        }

        // 2. Hit highlights over shrunk text words
        if (this._mode === "playing") {
          for (var i = 0; i < this._targets.length; i++) {
            var tg = this._targets[i];
            if (tg.hitFlash <= 0) continue;
            ctx.save();
            ctx.globalAlpha = tg.hitFlash * 0.34;
            ctx.fillStyle = pal.gold;
            ctx.fillRect(tg.x - 1, tg.y - 1, tg.w + 2, tg.h + 2);
            ctx.globalAlpha = tg.hitFlash * 0.85;
            ctx.strokeStyle = pal.goldBright;
            ctx.lineWidth = 1.5;
            ctx.strokeRect(tg.x - 1, tg.y - 1, tg.w + 2, tg.h + 2);
            ctx.restore();
          }

          if (this._mascotBumper && this._mascotBumper.hitFlash > 0) {
            var mb = this._mascotBumper;
            ctx.save();
            ctx.globalAlpha = mb.hitFlash * 0.7;
            ctx.strokeStyle = pal.goldBright;
            ctx.lineWidth = 3;
            ctx.beginPath();
            ctx.arc(mb.x, mb.y, mb.r + (1 - mb.hitFlash) * 14, 0, Math.PI * 2);
            ctx.stroke();
            ctx.restore();
          }
        }

        // 3. Articulated mechanical arms (desktop) + pinball paddles (desktop & mobile peeking)
        for (var fIdx = 0; fIdx < this._flippers.length; fIdx++) {
          if (this._isDesktop) {
            this._drawMechanicalArm(ctx, this._flippers[fIdx], pal, deployAlpha);
          } else if (deployAlpha > 0.08) {
            ctx.save();
            ctx.globalAlpha = deployAlpha;
            this._drawMechanicalArm(ctx, this._flippers[fIdx], pal, deployAlpha);
            ctx.restore();
          }
          this._drawFlipper(ctx, this._flippers[fIdx], pal, 0.86 + deployAlpha * 0.12);
        }

        // 4. Particles
        for (var p = 0; p < this._particles.length; p++) {
          var pt = this._particles[p];
          ctx.save();
          ctx.globalAlpha = clamp(pt.life, 0, 1);
          ctx.fillStyle = pt.color;
          ctx.beginPath();
          ctx.arc(pt.x, pt.y, pt.size, 0, Math.PI * 2);
          ctx.fill();
          ctx.restore();
        }

        // 5. Ball + trail
        if (this._ball) {
          var b = this._ball;
          for (var t = 0; t < b.trail.length; t++) {
            var tp = b.trail[t];
            var ratio = (t + 1) / b.trail.length;
            ctx.save();
            ctx.globalAlpha = ratio * 0.24;
            ctx.fillStyle = pal.gold;
            ctx.beginPath();
            ctx.arc(tp.x, tp.y, b.r * (0.45 + ratio * 0.45), 0, Math.PI * 2);
            ctx.fill();
            ctx.restore();
          }

          ctx.save();
          var grad = ctx.createRadialGradient(
            b.x - b.r * 0.35, b.y - b.r * 0.35, 1,
            b.x, b.y, b.r
          );
          grad.addColorStop(0, "#fffdf5");
          grad.addColorStop(0.35, pal.goldBright);
          grad.addColorStop(0.85, pal.gold);
          grad.addColorStop(1, pal.accent);

          ctx.shadowColor = pal.lampGlow;
          ctx.shadowBlur = 10;
          ctx.fillStyle = grad;
          ctx.beginPath();
          ctx.arc(b.x, b.y, b.r, 0, Math.PI * 2);
          ctx.fill();

          ctx.shadowBlur = 0;
          ctx.strokeStyle = pal.ink;
          ctx.lineWidth = 1.25;
          ctx.stroke();
          ctx.restore();
        }

        // 6. Floating score popups
        if (this._floaters.length > 0) {
          ctx.save();
          ctx.font = '700 11px ui-monospace, SFMono-Regular, "JetBrains Mono", Menlo, monospace';
          ctx.textAlign = "center";
          for (var fi = 0; fi < this._floaters.length; fi++) {
            var fo = this._floaters[fi];
            ctx.globalAlpha = clamp(fo.life, 0, 1);
            ctx.fillStyle = pal.accent;
            ctx.fillText(fo.text, fo.x, fo.y);
          }
          ctx.restore();
        }
      }

      _loop(now) {
        this._rafId = window.requestAnimationFrame(this._onLoop);
        if (!this._enabled) return;

        var dt = Math.min(0.033, Math.max(0.001, (now - this._lastFrame) / 1000));
        this._lastFrame = now;

        this._stepLeds(now);
        this._stepPhysics(dt);
        this._draw();
      }
    }

    window.customElements.define("pinball-stage", PinballStage);
  }
})();
