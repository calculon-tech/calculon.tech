// Global leaderboard API calls, 30s nudge state, and desktop/mobile score DOM syncing.
import {
  HIGH_SCORE_KEY,
  USERNAME_KEY,
  formatScore,
  saveStorage,
  scoresApiUrl,
  setNudgeCookie
} from "./storage.mjs";

export function fetchLeaderboard(stage) {
  let url = scoresApiUrl();
  if (stage._username) {
    url += "?name=" + encodeURIComponent(stage._username);
  }
  if (!window.fetch) return;
  window.fetch(url, { headers: { accept: "application/json" } })
    .then(function (res) {
      if (!res.ok) throw new Error("HTTP " + res.status);
      return res.json();
    })
    .then(function (data) {
      stage._globalBoard = Array.isArray(data.top) ? data.top : [];
      stage._globalTotal = Number.isFinite(data.total) ? data.total : stage._globalBoard.length;
      stage._globalYou = data.you || null;
      if (stage._globalYou && stage._globalYou.score > stage._highScore) {
        stage._highScore = stage._globalYou.score;
        saveStorage(HIGH_SCORE_KEY, stage._highScore);
      }
      updateScorePanel(stage);
    })
    .catch(function () {
      stage._globalBoard = [];
      updateScorePanel(stage);
    });
}

export function submitScore(stage, fromUserAction) {
  const rawName = stage._sbName ? stage._sbName.value.trim() : stage._username.trim();
  const best = Math.max(stage._highScore, stage._score);

  if (!rawName) {
    if (fromUserAction) setBoardStatus(stage, "Enter a username (max 12 chars).", true);
    return;
  }
  if (rawName.length > 12 || !/^[A-Za-z0-9 _.-]{1,12}$/.test(rawName)) {
    if (fromUserAction) setBoardStatus(stage, "Use 1–12 letters, numbers, or _ . -", true);
    return;
  }
  if (best < 1) {
    if (fromUserAction) setBoardStatus(stage, "Play a round to set a score first!", true);
    return;
  }

  stage._username = rawName;
  saveStorage(USERNAME_KEY, rawName);
  if (stage._sbSubmit) stage._sbSubmit.disabled = true;
  if (stage._mbSubmit) stage._mbSubmit.disabled = true;
  setBoardStatus(stage, "Submitting...", false);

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
      stage._globalBoard = Array.isArray(data.top) ? data.top : stage._globalBoard;
      stage._globalTotal = Number.isFinite(data.total) ? data.total : stage._globalBoard.length;
      stage._globalYou = data.you || stage._globalYou;
      const rankText = stage._globalYou ? ("Ranked #" + stage._globalYou.rank) : "Saved!";
      setBoardStatus(stage, rankText + " on leaderboard", false);
      updateScorePanel(stage);
    })
    .catch(function (err) {
      setBoardStatus(stage, err && err.message ? err.message : "Could not reach leaderboard", true);
    })
    .finally(function () {
      if (stage._sbSubmit) stage._sbSubmit.disabled = false;
      if (stage._mbSubmit) stage._mbSubmit.disabled = false;
    });
}

export function setBoardStatus(stage, msg, isErr) {
  stage._boardStatus = msg || "";
  const nodes = [stage._sbStatus, stage._mbStatus];
  for (let i = 0; i < nodes.length; i++) {
    if (!nodes[i]) continue;
    nodes[i].textContent = stage._boardStatus;
    nodes[i].hidden = !stage._boardStatus;
    nodes[i].classList.toggle("is-err", Boolean(isErr));
  }
}

export function triggerLeaderboardNudge(stage) {
  stage._nudged = true;
  setNudgeCookie();
  if (stage._sbNudge) stage._sbNudge.hidden = false;
  if (stage._mbNudge) stage._mbNudge.hidden = false;
  stage._pulseLed("ACT");
}

export function dismissNudge(stage) {
  stage._nudged = true;
  setNudgeCookie();
  if (stage._sbNudge) stage._sbNudge.hidden = true;
  if (stage._mbNudge) stage._mbNudge.hidden = true;
}

export function updateScorePanel(stage) {
  const playing = stage._mode === "playing";
  const best = Math.max(stage._highScore, stage._score);

  if (stage._sbLive) stage._sbLive.hidden = !playing;
  if (stage._sbQuit) stage._sbQuit.hidden = !playing;
  if (stage._sbScore) stage._sbScore.textContent = formatScore(stage._score);
  if (stage._sbBalls) stage._sbBalls.textContent = String(stage._balls);
  if (stage._sbCombo) stage._sbCombo.textContent = stage._combo + "x";
  if (stage._sbHits) stage._sbHits.textContent = String(stage._hits);
  if (stage._sbBest) stage._sbBest.textContent = formatScore(best);

  if (stage._mbScore) stage._mbScore.textContent = formatScore(stage._score);
  if (stage._mbBalls) stage._mbBalls.textContent = String(stage._balls);
  if (stage._mbCombo) stage._mbCombo.textContent = stage._combo + "x";
  if (stage._mbBest) stage._mbBest.textContent = formatScore(best);

  const rankStr = stage._globalYou ? ("#" + stage._globalYou.rank) : "--";
  if (stage._sbLiveRank) stage._sbLiveRank.textContent = rankStr;

  if (stage._sbYouRank) {
    if (stage._globalYou) {
      stage._sbYouRank.textContent =
        "Global rank #" + stage._globalYou.rank +
        (stage._globalTotal > 0 ? " of " + stage._globalTotal : "") +
        " (" + stage._globalYou.name + ")";
    } else if (best > 0) {
      stage._sbYouRank.textContent = "Local best · not on leaderboard yet";
    } else {
      stage._sbYouRank.textContent = "Click either rack to play";
    }
  }

  if (stage._sbLog) {
    stage._sbLog.innerHTML = "";
    for (let i = 0; i < Math.min(3, stage._hitLog.length); i++) {
      const entry = stage._hitLog[i];
      const li = document.createElement("li");
      const wSpan = document.createElement("span");
      wSpan.className = "pb-sb-word";
      wSpan.textContent = entry.word;
      const pSpan = document.createElement("span");
      pSpan.className = "pb-sb-pts";
      pSpan.textContent = "+" + entry.pts;
      li.appendChild(wSpan);
      li.appendChild(pSpan);
      stage._sbLog.appendChild(li);
    }
  }

  if (stage._sbTotal) {
    stage._sbTotal.textContent = stage._globalTotal > 0 ? (stage._globalTotal + " players") : "";
  }

  const boards = [
    { el: stage._sbBoard, limit: playing ? 5 : 7 },
    { el: stage._mbBoard, limit: 5 }
  ];
  const myLower = stage._username ? stage._username.toLowerCase() : "";
  for (let bi = 0; bi < boards.length; bi++) {
    const boardEl = boards[bi].el;
    if (!boardEl) continue;
    boardEl.innerHTML = "";
    if (stage._globalBoard.length === 0) {
      const empty = document.createElement("li");
      empty.className = "pb-sb-empty";
      empty.textContent = "No global scores yet. Be #1!";
      boardEl.appendChild(empty);
    } else {
      for (let r = 0; r < Math.min(boards[bi].limit, stage._globalBoard.length); r++) {
        const row = stage._globalBoard[r];
        const item = document.createElement("li");
        if (myLower && row.name.toLowerCase() === myLower) {
          item.className = "is-you";
        }
        const rk = document.createElement("span");
        rk.className = "pb-lb-rank";
        rk.textContent = "#" + row.rank;
        const nm = document.createElement("span");
        nm.className = "pb-lb-name";
        nm.textContent = row.name;
        const sc = document.createElement("span");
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
