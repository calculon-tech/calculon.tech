// Canvas rendering for mechanical arms, flippers, cabinet rails, targets, particles, ball, and popups.
import { clamp, easeOutCubic } from "./storage.mjs";
import { solveElbow } from "./physics.mjs";

export function drawMechanicalArm(ctx, fl, pal, deployAlpha) {
  const isLeft = fl.side === "left";
  const dir = isLeft ? 1 : -1;
  const bx = fl.baseX + dir * 10;
  const by = fl.baseY;
  const wx = fl.x;
  const wy = fl.y;

  // Solve 2-link IK elbow bending upward/outward naturally
  const reach = Math.hypot(fl.deployedX - bx, fl.deployedY - by);
  const L1 = Math.max(70, reach * 0.56);
  const L2 = Math.max(66, reach * 0.54);
  const elbow = solveElbow(bx, by, wx, wy, L1, L2, isLeft ? 1 : -1);

  ctx.save();
  ctx.globalAlpha = 0.88 + deployAlpha * 0.12;
  ctx.lineCap = "round";
  ctx.lineJoin = "round";

  // 1. Wall-mounted servo bracket bolted to outer rack edge
  const plateW = 16;
  const plateH = 44;
  const plateX = isLeft ? 0 : fl.baseX - plateW;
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
  const joints = [
    { x: bx, y: by, r: 6.5 },
    { x: elbow.x, y: elbow.y, r: 6 }
  ];
  for (let j = 0; j < joints.length; j++) {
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

export function drawFlipper(ctx, fl, pal, alpha) {
  const tipX = fl.x + Math.cos(fl.angle) * fl.length;
  const tipY = fl.y + Math.sin(fl.angle) * fl.length;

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

export function drawStage(stage) {
  const ctx = stage._ctx;
  const pf = stage._playfield;
  const pal = stage._palette;
  if (!ctx || !pal) return;

  ctx.clearRect(0, 0, pf.width, pf.height);
  const deployAlpha = easeOutCubic(stage._deploy);

  // 1. Center pinball cabinet frame + guide rails (fades in smoothly as arms deploy!)
  if (deployAlpha > 0.02) {
    const corner = stage._isDesktop ? 62 : 42;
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
    for (let rIdx = 0; rIdx < stage._rails.length; rIdx++) {
      const rail = stage._rails[rIdx];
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
  if (stage._mode === "playing") {
    for (let i = 0; i < stage._targets.length; i++) {
      const tg = stage._targets[i];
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

    if (stage._mascotBumper && stage._mascotBumper.hitFlash > 0) {
      const mb = stage._mascotBumper;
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
  for (let fIdx = 0; fIdx < stage._flippers.length; fIdx++) {
    if (stage._isDesktop) {
      drawMechanicalArm(ctx, stage._flippers[fIdx], pal, deployAlpha);
    } else if (deployAlpha > 0.08) {
      ctx.save();
      ctx.globalAlpha = deployAlpha;
      drawMechanicalArm(ctx, stage._flippers[fIdx], pal, deployAlpha);
      ctx.restore();
    }
    drawFlipper(ctx, stage._flippers[fIdx], pal, 0.86 + deployAlpha * 0.12);
  }

  // 4. Particles
  for (let p = 0; p < stage._particles.length; p++) {
    const pt = stage._particles[p];
    ctx.save();
    ctx.globalAlpha = clamp(pt.life, 0, 1);
    ctx.fillStyle = pt.color;
    ctx.beginPath();
    ctx.arc(pt.x, pt.y, pt.size, 0, Math.PI * 2);
    ctx.fill();
    ctx.restore();
  }

  // 5. Ball + trail
  if (stage._ball) {
    const b = stage._ball;
    for (let t = 0; t < b.trail.length; t++) {
      const tp = b.trail[t];
      const ratio = (t + 1) / b.trail.length;
      ctx.save();
      ctx.globalAlpha = ratio * 0.24;
      ctx.fillStyle = pal.gold;
      ctx.beginPath();
      ctx.arc(tp.x, tp.y, b.r * (0.45 + ratio * 0.45), 0, Math.PI * 2);
      ctx.fill();
      ctx.restore();
    }

    ctx.save();
    const grad = ctx.createRadialGradient(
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
  if (stage._floaters.length > 0) {
    ctx.save();
    ctx.font = '700 11px ui-monospace, SFMono-Regular, "JetBrains Mono", Menlo, monospace';
    ctx.textAlign = "center";
    for (let fi = 0; fi < stage._floaters.length; fi++) {
      const fo = stage._floaters[fi];
      ctx.globalAlpha = clamp(fo.life, 0, 1);
      ctx.fillStyle = pal.accent;
      ctx.fillText(fo.text, fo.x, fo.y);
    }
    ctx.restore();
  }
}
