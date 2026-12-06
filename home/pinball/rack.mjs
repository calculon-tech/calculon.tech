// Server rack 1U network switch & console blade DOM builders and top/ps readouts.
import { clamp, formatTime, padEnd, padStart } from "./storage.mjs";

export const TOP_PROCS = [
  { pid: 1042, user: "calculon", baseCpu: 4.2, mem: 3.1, cmd: "calculond" },
  { pid: 819,  user: "www",      baseCpu: 2.1, mem: 4.8, cmd: "httpd" },
  { pid: 412,  user: "root",     baseCpu: 1.4, mem: 2.8, cmd: "switchd" },
  { pid: 1337, user: "guest",    baseCpu: 0.9, mem: 1.2, cmd: "pinballd" },
  { pid: 604,  user: "root",     baseCpu: 0.6, mem: 1.5, cmd: "netd" },
  { pid: 951,  user: "guest",    baseCpu: 0.5, mem: 2.2, cmd: "elm-runtime" },
  { pid: 211,  user: "root",     baseCpu: 0.2, mem: 0.4, cmd: "systemd-logd" },
  { pid: 508,  user: "root",     baseCpu: 0.1, mem: 0.3, cmd: "sshd" }
];

export const PS_PROCS = [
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
  const filled = clamp(Math.round(ratio * width), 0, width);
  let out = "";
  for (let i = 0; i < width; i++) out += i < filled ? "|" : ".";
  return "[" + out + "]";
}

export function renderTopText(tick, playing, score) {
  const now = new Date();
  const l1 = (0.14 + Math.abs(Math.sin(tick * 0.37)) * 0.28 + (playing ? 0.42 : 0)).toFixed(2);
  const l2 = (0.21 + Math.abs(Math.cos(tick * 0.19)) * 0.14 + (playing ? 0.18 : 0)).toFixed(2);
  const l3 = (0.18 + (playing ? 0.08 : 0)).toFixed(2);
  const us = (2.8 + Math.abs(Math.sin(tick * 0.6)) * 4.5 + (playing ? 9.4 : 0)).toFixed(1);
  const sy = (1.1 + Math.abs(Math.cos(tick * 0.45)) * 1.8 + (playing ? 2.1 : 0)).toFixed(1);
  const id = Math.max(10, 100 - parseFloat(us) - parseFloat(sy)).toFixed(1);
  const usedMem = Math.round(4182 + Math.sin(tick * 0.25) * 48 + (playing ? 128 : 0));

  const lines = [
    "top - " + formatTime(now) + " up 42d, load: " + l1 + ", " + l2 + ", " + l3,
    "Tasks:  94 total,   " + (playing ? "2" : "1") + " running,  92 sleeping",
    "%Cpu(s): " + padStart(us, 4) + " us, " + padStart(sy, 4) + " sy, " + padStart(id, 4) + " id",
    "MiB Mem: 16384 total, " + padStart(usedMem, 4) + " used",
    "",
    "  PID USER     %CPU %MEM COMMAND"
  ];

  for (let i = 0; i < TOP_PROCS.length; i++) {
    const p = TOP_PROCS[i];
    const jitter = Math.sin(tick * 0.8 + i * 1.7) * 0.6;
    const cpu = Math.max(0.1, p.baseCpu + jitter + (playing && p.cmd === "pinballd" ? 11.4 : 0));
    const cmd = p.cmd === "pinballd" && playing ? "pinballd :" + score : p.cmd;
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

export function renderPsText(tick, playing, balls) {
  const cpuRatio = clamp(0.18 + Math.abs(Math.sin(tick * 0.41)) * 0.22 + (playing ? 0.34 : 0), 0.08, 0.96);
  const memRatio = clamp(0.32 + Math.sin(tick * 0.17) * 0.04 + (playing ? 0.08 : 0), 0.1, 0.9);
  const ioRatio  = clamp(0.10 + Math.abs(Math.cos(tick * 0.63)) * 0.18 + (playing ? 0.25 : 0), 0.05, 0.92);

  const lines = [
    "CPU " + meterBar(cpuRatio, 10) + " " + padStart(Math.round(cpuRatio * 100), 2) + "%",
    "MEM " + meterBar(memRatio, 10) + " " + padStart(Math.round(memRatio * 100), 2) + "%",
    "I/O " + meterBar(ioRatio, 10)  + " " + padStart(Math.round(ioRatio * 100), 2) + "%",
    "",
    "USER      PID %CPU STAT COMMAND"
  ];

  for (let i = 0; i < PS_PROCS.length; i++) {
    const p = PS_PROCS[i];
    const cpu = Math.max(0.1, p.cpu + Math.cos(tick * 0.7 + i * 1.3) * 0.3 + (playing && p.pid === 1337 ? 10.8 : 0));
    let cmd = p.cmd;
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

export function buildSwitchUnit(modelName, unitTag, portCount, sideName) {
  const unit = document.createElement("div");
  unit.className = "pb-rack-unit pb-switch";
  unit.setAttribute("aria-hidden", "true");

  const earL = document.createElement("span");
  earL.className = "pb-rack-ear pb-rack-ear--l";
  const earR = document.createElement("span");
  earR.className = "pb-rack-ear pb-rack-ear--r";

  const body = document.createElement("div");
  body.className = "pb-switch-body";

  const topRow = document.createElement("div");
  topRow.className = "pb-switch-top";
  topRow.innerHTML =
    '<span class="pb-switch-model">' + modelName + '</span>' +
    '<span class="pb-switch-u">' + unitTag + '</span>';

  const statusRow = document.createElement("div");
  statusRow.className = "pb-switch-status";
  const statusDefs = [
    { label: "PWR",  tone: "green", steady: true },
    { label: "SYS",  tone: "amber", steady: true },
    { label: "ACT",  tone: "gold",  period: 420 },
    { label: "10G",  tone: "green", period: 780 }
  ];
  const ledNodes = [];
  for (let s = 0; s < statusDefs.length; s++) {
    const st = document.createElement("span");
    st.className = "pb-sw-st";
    const dot = document.createElement("span");
    dot.className = "pb-led pb-led--" + statusDefs[s].tone + (statusDefs[s].steady ? " is-on" : "");
    const lbl = document.createElement("span");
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

  const portsGrid = document.createElement("div");
  portsGrid.className = "pb-switch-ports";
  for (let i = 0; i < portCount; i++) {
    const port = document.createElement("div");
    port.className = "pb-port";

    const leds = document.createElement("div");
    leds.className = "pb-port-leds";
    const linkLed = document.createElement("span");
    const isActivePort = (i % 5 !== 4);
    linkLed.className = "pb-led pb-led--tiny pb-led--green" + (isActivePort ? " is-on" : "");
    const actLed = document.createElement("span");
    actLed.className = "pb-led pb-led--tiny pb-led--amber";
    leds.appendChild(linkLed);
    leds.appendChild(actLed);

    const jack = document.createElement("div");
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

export function buildConsoleBlade(title, unitTag, extraClass) {
  const unit = document.createElement("div");
  unit.className = "pb-rack-unit pb-console-blade" + (extraClass ? " " + extraClass : "");
  unit.setAttribute("aria-hidden", "true");

  const earL = document.createElement("span");
  earL.className = "pb-rack-ear pb-rack-ear--l";
  const earR = document.createElement("span");
  earR.className = "pb-rack-ear pb-rack-ear--r";

  const body = document.createElement("div");
  body.className = "pb-blade-body";

  const hdr = document.createElement("div");
  hdr.className = "pb-blade-hdr";
  hdr.innerHTML =
    '<span class="pb-blade-title">' + title + '</span>' +
    '<span class="pb-switch-u">' + unitTag + '</span>';

  const pre = document.createElement("pre");
  pre.className = "pb-readout";

  body.appendChild(hdr);
  body.appendChild(pre);
  unit.appendChild(earL);
  unit.appendChild(body);
  unit.appendChild(earR);

  return { el: unit, pre: pre };
}
