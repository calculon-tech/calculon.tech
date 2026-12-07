// WebAuthn Passkey helpers for claiming/signing in to a pinball leaderboard handle.

function b64urlDecode(str) {
  const s = String(str || "").replace(/-/g, "+").replace(/_/g, "/");
  const pad = s.length % 4 === 0 ? "" : "=".repeat(4 - (s.length % 4));
  const bin = window.atob(s + pad);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) {
    bytes[i] = bin.charCodeAt(i);
  }
  return bytes;
}

function b64urlEncode(buf) {
  const bytes = buf instanceof Uint8Array ? buf : new Uint8Array(buf);
  let bin = "";
  for (let i = 0; i < bytes.length; i++) {
    bin += String.fromCharCode(bytes[i]);
  }
  return window.btoa(bin).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/g, "");
}

export function isPasskeySupported() {
  if (typeof window === "undefined" || typeof navigator === "undefined") return false;
  if (!window.PublicKeyCredential || !navigator.credentials) return false;
  if (typeof navigator.credentials.create !== "function" || typeof navigator.credentials.get !== "function") {
    return false;
  }
  if (!window.location || window.location.protocol !== "https:") return false;
  const host = String(window.location.hostname || "").toLowerCase();
  return host === "calculon.tech" || host.endsWith(".calculon.tech");
}

async function postJson(url, body) {
  const res = await window.fetch(url, {
    method: "POST",
    credentials: "same-origin",
    headers: {
      "content-type": "application/json",
      "accept": "application/json"
    },
    body: JSON.stringify(body || {})
  });
  let data = null;
  try {
    data = await res.json();
  } catch (_) {}
  if (!res.ok) {
    const msg = data && typeof data.error === "string" && data.error.trim()
      ? data.error.trim()
      : "HTTP " + res.status;
    throw new Error(msg);
  }
  return data || {};
}

function friendlyError(err, fallback) {
  if (err && err.name === "NotAllowedError") return "Passkey cancelled";
  if (err && err.name === "InvalidStateError") return "Passkey already exists on this device";
  if (err && err.name === "NotSupportedError") return "Passkey not supported on this device";
  if (err && typeof err.message === "string" && err.message.trim()) return err.message.trim();
  return fallback;
}

export function createPinballPasskey(app) {
  function emitResult(payload) {
    if (!app || !app.ports || !app.ports.pinballPasskeyResult) return;
    app.ports.pinballPasskeyResult.send(payload);
  }

  async function register(name) {
    const trimmed = typeof name === "string" ? name.trim() : "";
    if (!trimmed) {
      emitResult({ ok: false, action: "register", name: null, error: "Enter a username first" });
      return;
    }
    if (!isPasskeySupported()) {
      emitResult({ ok: false, action: "register", name: null, error: "Passkeys unavailable here" });
      return;
    }
    try {
      const opts = await postJson("/home/api/passkey/register/options", { name: trimmed });
      const cred = await navigator.credentials.create({
        publicKey: {
          challenge: b64urlDecode(opts.challenge),
          rp: opts.rp,
          user: {
            id: b64urlDecode(opts.user.id),
            name: opts.user.name,
            displayName: opts.user.displayName || opts.user.name
          },
          pubKeyCredParams: [
            { type: "public-key", alg: -7 },
            { type: "public-key", alg: -257 }
          ],
          authenticatorSelection: {
            residentKey: "required",
            requireResidentKey: true,
            userVerification: "preferred"
          },
          attestation: "none",
          timeout: 60000
        }
      });

      if (!cred || !cred.response) {
        throw new Error("No passkey credential returned");
      }

      const pubKeyBuf = typeof cred.response.getPublicKey === "function"
        ? cred.response.getPublicKey()
        : null;
      const pubKeyAlg = typeof cred.response.getPublicKeyAlgorithm === "function"
        ? cred.response.getPublicKeyAlgorithm()
        : null;
      const authDataBuf = typeof cred.response.getAuthenticatorData === "function"
        ? cred.response.getAuthenticatorData()
        : null;

      if (!pubKeyBuf || pubKeyAlg === null || !authDataBuf) {
        throw new Error("Browser does not support passkey key export");
      }

      const res = await postJson("/home/api/passkey/register/verify", {
        challengeToken: opts.challengeToken,
        id: cred.id,
        rawId: b64urlEncode(cred.rawId),
        clientDataJSON: b64urlEncode(cred.response.clientDataJSON),
        authenticatorData: b64urlEncode(authDataBuf),
        publicKey: b64urlEncode(pubKeyBuf),
        publicKeyAlgorithm: pubKeyAlg
      });

      emitResult({
        ok: true,
        action: "register",
        name: (res && res.name) || trimmed,
        error: null
      });
    } catch (err) {
      emitResult({
        ok: false,
        action: "register",
        name: null,
        error: friendlyError(err, "Passkey registration failed")
      });
    }
  }

  async function login() {
    if (!isPasskeySupported()) {
      emitResult({ ok: false, action: "login", name: null, error: "Passkeys unavailable here" });
      return;
    }
    try {
      const opts = await postJson("/home/api/passkey/login/options", {});
      const cred = await navigator.credentials.get({
        publicKey: {
          challenge: b64urlDecode(opts.challenge),
          rpId: opts.rpId,
          userVerification: "preferred",
          timeout: 60000
        }
      });

      if (!cred || !cred.response) {
        throw new Error("No passkey returned");
      }

      const res = await postJson("/home/api/passkey/login/verify", {
        challengeToken: opts.challengeToken,
        id: cred.id,
        clientDataJSON: b64urlEncode(cred.response.clientDataJSON),
        authenticatorData: b64urlEncode(cred.response.authenticatorData),
        signature: b64urlEncode(cred.response.signature)
      });

      emitResult({
        ok: true,
        action: "login",
        name: (res && res.name) || null,
        error: null
      });
    } catch (err) {
      emitResult({
        ok: false,
        action: "login",
        name: null,
        error: friendlyError(err, "Passkey sign-in failed")
      });
    }
  }

  async function logout() {
    try {
      await postJson("/home/api/passkey/logout", {});
      emitResult({ ok: true, action: "logout", name: null, error: null });
    } catch (err) {
      emitResult({
        ok: false,
        action: "logout",
        name: null,
        error: friendlyError(err, "Sign-out failed")
      });
    }
  }

  return { register, login, logout };
}
