// Visitor OS/browser detection and clipboard helper.

export function buildVisitorInfo(user) {
  const ua = (navigator && navigator.userAgent) || "";
  const platform = (navigator && navigator.userAgentData && navigator.userAgentData.platform) || "";
  let device = "";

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

  let browser = "";
  if (/Edg\//i.test(ua)) {
    browser = "Edge";
  } else if (/Firefox\//i.test(ua) || /FxiOS\//i.test(ua)) {
    browser = "Firefox";
  } else if (/Chrome\//i.test(ua) || /CriOS\//i.test(ua)) {
    browser = "Chrome";
  } else if (/Safari\//i.test(ua)) {
    browser = "Safari";
  }

  const parts = [];
  if (device) parts.push(device);
  if (browser) parts.push(browser);
  return parts.length ? user + " \u2014 " + parts.join(" \u00b7 ") : user;
}

export function copyToClipboard(text, onDone) {
  if (navigator.clipboard && navigator.clipboard.writeText) {
    navigator.clipboard.writeText(text).then(onDone, function () {});
  }
}
