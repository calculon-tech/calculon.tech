// Validates config.json and emits dist/home/config.js for boot.js.
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, relative, resolve } from "node:path";

const rootDir = resolve(".");
const configPath = resolve(rootDir, "config.json");
const outPath = resolve(rootDir, "dist/home/config.js");

function fail(msg) {
  console.error(`config.json validation failed: ${msg}`);
  process.exit(1);
}

let raw;
try {
  raw = readFileSync(configPath, "utf8");
} catch (err) {
  fail(`cannot read ${configPath}: ${err.message}`);
}

let cfg;
try {
  cfg = JSON.parse(raw);
} catch (err) {
  fail(`invalid JSON: ${err.message}`);
}

if (!cfg || typeof cfg !== "object" || Array.isArray(cfg)) {
  fail("root must be a JSON object");
}

for (const key of ["site", "finger", "contact"]) {
  if (!cfg[key] || typeof cfg[key] !== "object" || Array.isArray(cfg[key])) {
    fail(`"${key}" must be an object`);
  }
}

if (!Array.isArray(cfg.projects)) {
  fail('"projects" must be an array');
}

cfg.projects.forEach((proj, idx) => {
  if (!proj || typeof proj !== "object" || Array.isArray(proj)) {
    fail(`projects[${idx}] must be an object`);
  }
  if (typeof proj.gitUrl !== "string" || !proj.gitUrl.trim()) {
    fail(`projects[${idx}].gitUrl must be a non-empty string`);
  }
  if (proj.forge !== undefined && !["forgejo", "github", "generic"].includes(proj.forge)) {
    fail(`projects[${idx}].forge must be "forgejo", "github", or "generic"`);
  }
});

if (!Array.isArray(cfg.startupCommands) || !cfg.startupCommands.every((c) => typeof c === "string")) {
  fail('"startupCommands" must be an array of strings');
}

if (cfg.site.statusLinks !== undefined) {
  if (!Array.isArray(cfg.site.statusLinks)) {
    fail('"site.statusLinks" must be an array');
  }
  cfg.site.statusLinks.forEach((link, idx) => {
    if (!link || typeof link.label !== "string" || typeof link.url !== "string") {
      fail(`site.statusLinks[${idx}] must have string "label" and "url"`);
    }
  });
}

if (cfg.contact.links !== undefined) {
  if (!Array.isArray(cfg.contact.links)) {
    fail('"contact.links" must be an array');
  }
  cfg.contact.links.forEach((link, idx) => {
    if (!link || typeof link.id !== "string" || typeof link.label !== "string" || typeof link.url !== "string") {
      fail(`contact.links[${idx}] must have string "id", "label", and "url"`);
    }
  });
}

if (cfg.finger.avatar !== undefined && typeof cfg.finger.avatar !== "string") {
  fail('"finger.avatar" must be a string');
}
if (cfg.finger.avatarAlt !== undefined && typeof cfg.finger.avatarAlt !== "string") {
  fail('"finger.avatarAlt" must be a string');
}

// Inline local relative .svg avatars so custom-element eye tracking works without an extra fetch.
delete cfg.finger.avatarSvg;
if (typeof cfg.finger.avatar === "string") {
  const avatar = cfg.finger.avatar.trim();
  const isLocalSvg =
    avatar.length > 0 &&
    !avatar.startsWith("/") &&
    !/^[a-zA-Z][a-zA-Z0-9+.-]*:/.test(avatar) &&
    !avatar.split(/[\\/]/).includes("..") &&
    avatar.toLowerCase().endsWith(".svg");

  if (isLocalSvg) {
    const svgPath = resolve(rootDir, avatar);
    const rel = relative(rootDir, svgPath);
    if (rel.startsWith("..") || rel.startsWith("/")) {
      fail(`finger.avatar escapes site root: ${avatar}`);
    }
    let svgText;
    try {
      svgText = readFileSync(svgPath, "utf8").trim();
    } catch (err) {
      fail(`cannot read finger.avatar "${avatar}": ${err.message}`);
    }
    if (!/<svg[\s>]/i.test(svgText)) {
      fail(`finger.avatar "${avatar}" does not contain an <svg> root`);
    }
    cfg.finger.avatarSvg = svgText;
  }
}

const serialized = JSON.stringify(cfg).replace(/\u2028/g, "\\u2028").replace(/\u2029/g, "\\u2029");

mkdirSync(dirname(outPath), { recursive: true });
writeFileSync(outPath, `window.__SITE_CONFIG__ = ${serialized};\n`, "utf8");
