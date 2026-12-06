// Pinball geometry helpers, TreeWalker text-target scanner, and physics substepping.
import { clamp, easeOutCubic, lerp, prefersReducedMotion } from "./storage.mjs";

export function segmentClosestPoint(px, py, ax, ay, bx, by) {
  const abx = bx - ax;
  const aby = by - ay;
  const lenSq = abx * abx + aby * aby;
  let t = lenSq > 0 ? ((px - ax) * abx + (py - ay) * aby) / lenSq : 0;
  t = clamp(t, 0, 1);
  return { x: ax + abx * t, y: ay + aby * t, t: t };
}

// 2-link planar inverse kinematics for mechanical arm elbow
export function solveElbow(bx, by, wx, wy, L1, L2, bendSign) {
  const dx = wx - bx;
  const dy = wy - by;
  let d = Math.hypot(dx, dy);
  const maxReach = Math.max(10, L1 + L2 - 2);
  if (d > maxReach) {
    L1 = L1 * (d / maxReach);
    L2 = L2 * (d / maxReach);
  }
  const minReach = Math.abs(L1 - L2) + 2;
  d = Math.max(d, minReach);
  const a = (L1 * L1 - L2 * L2 + d * d) / (2 * d);
  const hSq = Math.max(0, L1 * L1 - a * a);
  const h = Math.sqrt(hSq);
  const mx = bx + (a * dx) / d;
  const my = by + (a * dy) / d;
  return {
    x: mx - (h * dy * bendSign) / d,
    y: my + (h * dx * bendSign) / d
  };
}

export function scanTextTargets(pf) {
  const root = document.getElementById("term-session");
  if (!root) {
    return { targets: [], mascotBumper: null };
  }

  const minY = pf.tableTop + 6;
  const maxY = pf.tableBottom - 108;
  const targets = [];
  const maxTargets = 320;
  let mascotBumper = null;

  const mascot = root.querySelector("mascot-avatar");
  if (mascot) {
    const mr = mascot.getBoundingClientRect();
    if (mr.width > 10 && mr.bottom > minY && mr.top < maxY) {
      mascotBumper = {
        x: mr.left + mr.width / 2,
        y: mr.top + mr.height / 2,
        r: Math.min(mr.width, mr.height) * 0.46,
        el: mascot,
        hitFlash: 0
      };
    }
  }

  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null, false);
  const range = document.createRange();
  let node;

  while ((node = walker.nextNode()) && targets.length < maxTargets) {
    const text = node.nodeValue;
    if (!text || !/\S/.test(text)) continue;

    const parent = node.parentElement;
    if (!parent || parent.offsetParent === null) continue;
    const pRect = parent.getBoundingClientRect();
    if (pRect.width < 2 || pRect.height < 2 || pRect.bottom < minY || pRect.top > maxY) {
      continue;
    }

    const regex = /\S+/g;
    let match;
    while ((match = regex.exec(text)) !== null && targets.length < maxTargets) {
      try {
        range.setStart(node, match.index);
        range.setEnd(node, match.index + match[0].length);
        const rect = range.getBoundingClientRect();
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

  return { targets, mascotBumper };
}

export function stepPhysics(stage, dt) {
  // Animate mechanical arm deployment smoothly between 0 and 1
  if (prefersReducedMotion()) {
    stage._deploy = stage._deployTarget;
  } else {
    const rate = 1 / 0.36;
    if (stage._deploy < stage._deployTarget) {
      stage._deploy = Math.min(stage._deployTarget, stage._deploy + dt * rate);
    } else if (stage._deploy > stage._deployTarget) {
      stage._deploy = Math.max(stage._deployTarget, stage._deploy - dt * rate);
    }
  }

  const eased = easeOutCubic(stage._deploy);
  for (let k = 0; k < stage._flippers.length; k++) {
    const flObj = stage._flippers[k];
    flObj.x = lerp(flObj.parkedX, flObj.deployedX, eased);
    flObj.y = lerp(flObj.parkedY, flObj.deployedY, eased);
    flObj.length = lerp(flObj.parkedLen, flObj.deployedLen, eased);
  }

  const substeps = 4;
  const sdt = dt / substeps;
  const pf = stage._playfield;
  const playing = stage._mode === "playing";

  if (playing) {
    stage._playSeconds += dt;
    if (stage._playSeconds >= 30 && !stage._nudged && !stage._submitOptIn && !stage._globalYou) {
      stage._triggerLeaderboardNudge();
    }
  }

  for (let s = 0; s < substeps; s++) {
    for (let i = 0; i < stage._flippers.length; i++) {
      const f = stage._flippers[i];
      const pressed = playing && (f.side === "left" ? stage._leftPressed : stage._rightPressed);
      const target = pressed ? f.activeAngle : f.restAngle;
      const diff = target - f.angle;
      const speed = pressed ? 24 : 13;
      const step = clamp(diff, -speed * sdt, speed * sdt);
      const prev = f.angle;
      f.angle += step;
      f.omega = (f.angle - prev) / sdt;
    }

    if (!playing) continue;

    if (!stage._ball) {
      if (stage._relaunchTimer > 0) {
        stage._relaunchTimer -= sdt;
        if (stage._relaunchTimer <= 0 && stage._balls > 0) {
          stage._launchBall();
        }
      }
      continue;
    }

    const b = stage._ball;
    b.vy += 760 * sdt;
    b.vx *= Math.pow(0.996, sdt * 60);
    b.vy *= Math.pow(0.998, sdt * 60);

    b.x += b.vx * sdt;
    b.y += b.vy * sdt;

    // Center pinball cabinet walls
    if (b.x - b.r < pf.tableLeft) {
      b.x = pf.tableLeft + b.r;
      b.vx = Math.abs(b.vx) * 0.88;
      stage._pulseLed("PORT");
    } else if (b.x + b.r > pf.tableRight) {
      b.x = pf.tableRight - b.r;
      b.vx = -Math.abs(b.vx) * 0.88;
      stage._pulseLed("PORT");
    }
    if (b.y - b.r < pf.tableTop) {
      b.y = pf.tableTop + b.r;
      b.vy = Math.abs(b.vy) * 0.88;
      stage._pulseLed("10G");
    }

    // Cabinet guide rails & slingshots
    for (let rIdx = 0; rIdx < stage._rails.length; rIdx++) {
      const rail = stage._rails[rIdx];
      const cp = segmentClosestPoint(b.x, b.y, rail.ax, rail.ay, rail.bx, rail.by);
      const dx = b.x - cp.x;
      const dy = b.y - cp.y;
      const dist = Math.hypot(dx, dy);
      const minDist = b.r + 3;
      if (dist < minDist && dist > 0.0001) {
        const nx = dx / dist;
        const ny = dy / dist;
        b.x = cp.x + nx * minDist;
        b.y = cp.y + ny * minDist;
        const vn = b.vx * nx + b.vy * ny;
        if (vn < 0) {
          const restitution = rIdx >= 4 ? 1.98 : 1.82;
          b.vx -= restitution * vn * nx;
          b.vy -= restitution * vn * ny;
          if (rIdx >= 4) {
            stage._spawnParticles(cp.x, cp.y, 5, stage._palette.goldBright);
            stage._pulseLed("ACT");
          }
        }
      }
    }

    // Flipper collisions
    for (let fIdx = 0; fIdx < stage._flippers.length; fIdx++) {
      const fl = stage._flippers[fIdx];
      const tipX = fl.x + Math.cos(fl.angle) * fl.length;
      const tipY = fl.y + Math.sin(fl.angle) * fl.length;
      const fcp = segmentClosestPoint(b.x, b.y, fl.x, fl.y, tipX, tipY);
      const fdx = b.x - fcp.x;
      const fdy = b.y - fcp.y;
      const fdist = Math.hypot(fdx, fdy);
      const fMin = b.r + fl.radius;
      if (fdist < fMin && fdist > 0.0001) {
        const fnx = fdx / fdist;
        const fny = fdy / fdist;
        b.x = fcp.x + fnx * fMin;
        b.y = fcp.y + fny * fMin;

        const rx = fcp.x - fl.x;
        const ry = fcp.y - fl.y;
        const fvx = -fl.omega * ry;
        const fvy = fl.omega * rx;

        const relVx = b.vx - fvx;
        const relVy = b.vy - fvy;
        const relVn = relVx * fnx + relVy * fny;

        if (relVn < 0) {
          const boost = Math.abs(fl.omega) > 2 ? 1.18 : 0.82;
          b.vx -= (1 + boost) * relVn * fnx;
          b.vy -= (1 + boost) * relVn * fny;
          if (Math.abs(fl.omega) > 2) {
            b.vx += fvx * 0.55;
            b.vy += fvy * 0.55 - 125;
            stage._spawnParticles(fcp.x, fcp.y, 7, stage._palette.goldBright);
            stage._pulseLed("ACT");
          }
        }
      }
    }

    // Mascot bumper collision
    if (stage._mascotBumper) {
      const mb = stage._mascotBumper;
      const mdx = b.x - mb.x;
      const mdy = b.y - mb.y;
      const mdist = Math.hypot(mdx, mdy);
      const mMin = b.r + mb.r;
      if (mdist < mMin && mdist > 0.0001) {
        const mnx = mdx / mdist;
        const mny = mdy / mdist;
        b.x = mb.x + mnx * mMin;
        b.y = mb.y + mny * mMin;
        const speedOut = Math.max(540, Math.hypot(b.vx, b.vy) * 1.15);
        b.vx = mnx * speedOut;
        b.vy = mny * speedOut;
        mb.hitFlash = 1;
        stage._awardPoints(100, mb.x, mb.y - mb.r, "MASCOT", "MASCOT +" + (100 * stage._combo));
        stage._spawnParticles(b.x, b.y, 16, stage._palette.goldBright);
        stage._pulseAllLeds();
        if (mb.el && typeof mb.el._triggerWink === "function") {
          mb.el._triggerWink();
        }
      }
    }

    // Live text-word AABB collisions
    for (let tIdx = 0; tIdx < stage._targets.length; tIdx++) {
      const tg = stage._targets[tIdx];
      if (tg.cooldown > 0) continue;

      const cx = clamp(b.x, tg.x, tg.x + tg.w);
      const cy = clamp(b.y, tg.y, tg.y + tg.h);
      const tdx = b.x - cx;
      const tdy = b.y - cy;
      const tdistSq = tdx * tdx + tdy * tdy;

      if (tdistSq < b.r * b.r) {
        let tnx, tny;
        if (tdistSq > 0.0001) {
          const tdist = Math.sqrt(tdistSq);
          tnx = tdx / tdist;
          tny = tdy / tdist;
          b.x = cx + tnx * b.r;
          b.y = cy + tny * b.r;
        } else {
          const dl = Math.abs(b.x - tg.x);
          const dr = Math.abs(tg.x + tg.w - b.x);
          const dt2 = Math.abs(b.y - tg.y);
          const db = Math.abs(tg.y + tg.h - b.y);
          const m = Math.min(dl, dr, dt2, db);
          if (m === dt2) { tnx = 0; tny = -1; b.y = tg.y - b.r; }
          else if (m === db) { tnx = 0; tny = 1; b.y = tg.y + tg.h + b.r; }
          else if (m === dl) { tnx = -1; tny = 0; b.x = tg.x - b.r; }
          else { tnx = 1; tny = 0; b.x = tg.x + tg.w + b.r; }
        }

        const tvn = b.vx * tnx + b.vy * tny;
        if (tvn < 0) {
          b.vx -= 2.02 * tvn * tnx;
          b.vy -= 2.02 * tvn * tny;
          b.vx += (Math.random() - 0.5) * 75;
          const curSpeed = Math.hypot(b.vx, b.vy);
          if (curSpeed < 300) {
            const scale = 300 / Math.max(curSpeed, 1);
            b.vx *= scale;
            b.vy *= scale;
          }
        }

        tg.hitFlash = 1;
        tg.cooldown = 0.14;
        stage._awardPoints(10, cx, cy, tg.word);
        stage._spawnParticles(cx, cy, 6, stage._palette.gold);
        stage._pulseLed("PORT");
        break;
      }
    }

    const spd = Math.hypot(b.vx, b.vy);
    if (spd > 1160) {
      const cap = 1160 / spd;
      b.vx *= cap;
      b.vy *= cap;
    }

    if (b.y - b.r > pf.tableBottom + 18) {
      stage._ball = null;
      stage._balls -= 1;
      stage._combo = 1;
      stage._updateScorePanel();
      stage._updateReadouts();
      if (stage._balls <= 0) {
        stage._showGameOver();
      } else {
        stage._relaunchTimer = 0.65;
      }
    }
  }

  if (stage._ball) {
    stage._ball.trail.push({ x: stage._ball.x, y: stage._ball.y });
    if (stage._ball.trail.length > 10) stage._ball.trail.shift();

    if (Math.hypot(stage._ball.vx, stage._ball.vy) < 42) {
      stage._stuckTimer += dt;
      if (stage._stuckTimer > 0.55) {
        stage._ball.vx += (Math.random() > 0.5 ? 1 : -1) * 190;
        stage._ball.vy -= 220;
        stage._stuckTimer = 0;
      }
    } else {
      stage._stuckTimer = 0;
    }
  }

  for (let j = 0; j < stage._targets.length; j++) {
    if (stage._targets[j].hitFlash > 0) {
      stage._targets[j].hitFlash = Math.max(0, stage._targets[j].hitFlash - dt * 2.6);
    }
    if (stage._targets[j].cooldown > 0) {
      stage._targets[j].cooldown = Math.max(0, stage._targets[j].cooldown - dt);
    }
  }

  if (stage._mascotBumper && stage._mascotBumper.hitFlash > 0) {
    stage._mascotBumper.hitFlash = Math.max(0, stage._mascotBumper.hitFlash - dt * 2.5);
  }

  for (let p = stage._particles.length - 1; p >= 0; p--) {
    const pt = stage._particles[p];
    pt.x += pt.vx * dt;
    pt.y += pt.vy * dt;
    pt.vy += 320 * dt;
    pt.life -= dt * 2.4;
    if (pt.life <= 0) stage._particles.splice(p, 1);
  }

  for (let flt = stage._floaters.length - 1; flt >= 0; flt--) {
    const fObj = stage._floaters[flt];
    fObj.y += fObj.vy * dt;
    fObj.life -= dt * 1.6;
    if (fObj.life <= 0) stage._floaters.splice(flt, 1);
  }
}
