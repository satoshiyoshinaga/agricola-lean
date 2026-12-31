(() => {
  "use strict";

  const appEl = document.getElementById("app");
  const toastEl = document.getElementById("toast");
  const modalRoot = document.getElementById("modal-root");

  const TIME_PRESETS = {
    unlimited: { label: "無制限", enabled: false, initialMin: 0, incrementSec: 0 },
    fast: { label: "各20分 +15秒", enabled: true, initialMin: 20, incrementSec: 15 },
    standard: { label: "各30分 +30秒", enabled: true, initialMin: 30, incrementSec: 30 },
    custom: { label: "個別設定", enabled: true, initialMin: 20, incrementSec: 15 },
  };

  const state = {
    cardsById: new Map(),
    hasLocalText: false,
    screen: "lobby",
    // Lobby config
    names: ["プレイヤー1", "プレイヤー2", "プレイヤー3", "プレイヤー4", "プレイヤー5"],
    preset: "fast",
    customClocks: Array.from({ length: 5 }, () => ({ initialMin: 20, incrementSec: 15 })),
    seed: "",
    demoMode: true,
    // Room data
    roomId: null,
    token: null,
    seat: 0,
    room: null,
    roomFetchedAtMs: 0,
    tab: "occ", // occ | minor | hand | table
    selectedOcc: null,
    selectedMinor: null,
    submitting: false,
    sse: null,
    tickTimer: null,
    toastTimer: null,
  };

  function escapeHtml(str) {
    return String(str ?? "")
      .replaceAll("&", "&amp;")
      .replaceAll("<", "&lt;")
      .replaceAll(">", "&gt;")
      .replaceAll('"', "&quot;")
      .replaceAll("'", "&#39;");
  }

  function showToast(msg, ms = 2600) {
    toastEl.textContent = msg;
    toastEl.classList.remove("hidden");
    clearTimeout(state.toastTimer);
    state.toastTimer = setTimeout(() => toastEl.classList.add("hidden"), ms);
  }

  function formatClock(ms) {
    const totalSec = Math.max(0, Math.ceil(ms / 1000));
    const h = Math.floor(totalSec / 3600);
    const m = Math.floor((totalSec % 3600) / 60);
    const s = totalSec % 60;
    const pad = (n) => String(n).padStart(2, "0");
    return h > 0 ? `${h}:${pad(m)}:${pad(s)}` : `${pad(m)}:${pad(s)}`;
  }

  function liveRemainingMs(clock) {
    if (!state.room || !state.room.timeEnabled || !clock.running) {
      return clock.remainingMs;
    }
    const elapsed = Math.max(0, Date.now() - state.roomFetchedAtMs);
    return Math.max(0, clock.remainingMs - elapsed);
  }

  async function loadCards() {
    const res = await fetch("/api/cards");
    const data = await res.json();
    if (data.ok && Array.isArray(data.cards)) {
      state.hasLocalText = !!data.hasLocalText;
      state.cardsById = new Map(data.cards.map((c) => [c.id, c]));
    }
  }

  function saveUrlParams() {
    if (!state.roomId) {
      history.replaceState(null, "", "/");
      return;
    }
    const q = new URLSearchParams({ room: state.roomId, seat: String(state.seat) });
    if (state.token) q.set("token", state.token);
    history.replaceState(null, "", `/?${q.toString()}`);
  }

  function connectSse() {
    if (state.sse) {
      state.sse.close();
      state.sse = null;
    }
    if (!state.roomId) return;
    const es = new EventSource(`/api/rooms/${encodeURIComponent(state.roomId)}/events`);
    es.onmessage = async (ev) => {
      try {
        const msg = JSON.parse(ev.data);
        if (msg.event === "connected") return;
        const prevPhase = state.room ? `${state.room.phaseKind}:${state.room.phaseValue}` : "";
        await fetchRoom(false);
        const nextPhase = state.room ? `${state.room.phaseKind}:${state.room.phaseValue}` : "";
        if (msg.event === "rotated" && prevPhase !== nextPhase) {
          state.selectedOcc = null;
          state.selectedMinor = null;
          state.tab = "occ";
          showToast("全員選択完了！残りのカードを左隣へ渡しました");
          render();
        } else if (msg.event === "draftComplete") {
          state.selectedOcc = null;
          state.selectedMinor = null;
          state.tab = "hand";
          showToast("7枚ドラフト完了！ラウンド1開始準備ができました", 3800);
          render();
        }
      } catch (_) {
        // ignore malformed heartbeat
      }
    };
    state.sse = es;
  }

  function startClockTicker() {
    if (state.tickTimer) clearInterval(state.tickTimer);
    state.tickTimer = setInterval(() => {
      if (state.screen !== "room" || !state.room || !state.room.timeEnabled) return;
      document.querySelectorAll("[data-clock-seat]").forEach((el) => {
        const idx = Number(el.getAttribute("data-clock-seat"));
        const clk = state.room.clocks[idx];
        if (!clk) return;
        const ms = liveRemainingMs(clk);
        el.textContent = formatClock(ms);
        el.classList.toggle("low", ms < 120000);
      });
    }, 500);
  }

  async function fetchRoom(shouldRender = true) {
    if (!state.roomId) return;
    const q = new URLSearchParams({ seat: String(state.seat) });
    if (state.token) q.set("token", state.token);
    const res = await fetch(`/api/rooms/${encodeURIComponent(state.roomId)}?${q.toString()}`);
    const data = await res.json();
    if (!data.ok) {
      showToast(data.message || "ルーム取得に失敗しました");
      if (res.status === 404 || res.status === 403) {
        state.roomId = null;
        state.room = null;
        state.screen = "lobby";
        saveUrlParams();
        render();
      }
      return;
    }
    state.room = data;
    state.roomFetchedAtMs = Date.now();
    state.screen = "room";
    // Clear stale selections if no longer in current draft pack
    const ph = data.privateHand;
    if (state.selectedOcc !== null && !ph.draftOccPack.includes(state.selectedOcc)) {
      state.selectedOcc = null;
    }
    if (state.selectedMinor !== null && !ph.draftMinorPack.includes(state.selectedMinor)) {
      state.selectedMinor = null;
    }
    if (shouldRender) render();
  }

  async function createRoom() {
    const presetCfg = TIME_PRESETS[state.preset];
    const perPlayer =
      state.preset === "custom"
        ? state.customClocks.map((c) => ({
            initialSec: Math.max(0, Number(c.initialMin) || 0) * 60,
            incrementSec: Math.max(0, Number(c.incrementSec) || 0),
          }))
        : Array.from({ length: 5 }, () => ({
            initialSec: presetCfg.initialMin * 60,
            incrementSec: presetCfg.incrementSec,
          }));

    const payload = {
      playerNames: state.names,
      seed: state.seed.trim() === "" ? null : Number(state.seed),
      timeControl: { enabled: presetCfg.enabled, perPlayer },
      demoMode: state.demoMode,
    };
    const res = await fetch("/api/rooms", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(payload),
    });
    const data = await res.json();
    if (!data.ok) {
      showToast(data.message || "ルーム作成に失敗しました");
      return;
    }
    state.roomId = data.roomId;
    state.seat = 0;
    state.token = data.seatTokens[0];
    state.room = data;
    state.roomFetchedAtMs = Date.now();
    state.screen = "room";
    state.tab = "occ";
    state.selectedOcc = null;
    state.selectedMinor = null;
    saveUrlParams();
    connectSse();
    render();
    showToast("席順をランダム決定してドラフトを開始しました！");
  }

  async function submitPick() {
    if (!state.room || state.submitting) return;
    if (state.selectedOcc === null || state.selectedMinor === null) return;
    state.submitting = true;
    render();
    try {
      const res = await fetch(`/api/rooms/${encodeURIComponent(state.roomId)}/draft-pick`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          seat: state.seat,
          token: state.token,
          occupation: state.selectedOcc,
          minor: state.selectedMinor,
        }),
      });
      const data = await res.json();
      if (!data.ok) {
        showToast(data.message || "確定できませんでした");
        return;
      }
      state.room = data;
      state.roomFetchedAtMs = Date.now();
      state.selectedOcc = null;
      state.selectedMinor = null;
      if (data.event === "rotated") {
        state.tab = "occ";
        showToast("全員確定！残りカードを左隣へ渡しました");
      } else if (data.event === "draftComplete") {
        state.tab = "hand";
        showToast("7枚ドラフト完了！ラウンド1開始準備ができました", 3800);
      } else {
        showToast("選択を確定しました。他家の選択待ちです");
      }
    } finally {
      state.submitting = false;
      render();
    }
  }

  function switchSeat(newSeat) {
    if (!state.room || !state.room.demoMode) return;
    state.seat = newSeat;
    state.selectedOcc = null;
    state.selectedMinor = null;
    saveUrlParams();
    fetchRoom(true);
  }

  function openShareModal() {
    if (!state.room) return;
    const urls = state.room.shareUrls || [];
    if (!urls.length) {
      showToast("招待リンクはホストまたは試遊モードのみ表示できます");
      return;
    }
    const rows = urls
      .map((url, idx) => {
        const name = escapeHtml(state.room.seatNames[idx]);
        const label = idx === 0 ? "（スタP）" : "";
        return `
          <div class="share-row">
            <div style="min-width:0;flex:1">
              <div><strong>席${idx + 1}: ${name}</strong> <span class="hint">${label}</span></div>
              <div class="share-url">${escapeHtml(url)}</div>
            </div>
            <button class="btn btn-secondary btn-small" data-copy-url="${escapeHtml(url)}">コピー</button>
          </div>
        `;
      })
      .join("");
    modalRoot.innerHTML = `
      <div class="modal-sheet">
        <div class="panel-title">
          <span>各席の招待リンク（ルーム #${escapeHtml(state.room.roomId)}）</span>
          <button class="btn btn-secondary btn-small" id="close-modal">閉じる</button>
        </div>
        <p class="hint" style="margin-bottom:8px">
          同じWi-Fi内のスマホから開く場合は、起動時に <code>--host 0.0.0.0</code> を使い、MacのローカルIPアドレスでアクセスしてください。
        </p>
        ${rows}
      </div>
    `;
    modalRoot.classList.remove("hidden");
    document.getElementById("close-modal").onclick = () => modalRoot.classList.add("hidden");
    modalRoot.onclick = (e) => {
      if (e.target === modalRoot) modalRoot.classList.add("hidden");
    };
    modalRoot.querySelectorAll("[data-copy-url]").forEach((btn) => {
      btn.onclick = async () => {
        const u = btn.getAttribute("data-copy-url");
        try {
          await navigator.clipboard.writeText(u);
          showToast("リンクをコピーしました");
        } catch (_) {
          prompt("このURLをコピーしてください", u);
        }
      };
    });
  }

  function renderCard(cardId, kindClass, selected, interactive, badgeLabel = "") {
    const c = state.cardsById.get(cardId);
    if (!c) {
      return `<div class="card-item ${kindClass} readonly"><strong>#${cardId}</strong></div>`;
    }
    const icons = [];
    if (c.hasBreadIcon) icons.push("パン");
    if (c.hasPanIcon) icons.push("鍋");
    if (c.isOven) icons.push("暖炉");
    if (c.passLeft) icons.push("左渡し");

    const metaParts = [];
    if (c.minPlayers > 1) metaParts.push(`${c.minPlayers}人〜`);
    if (c.prerequisite) metaParts.push(`前提: ${escapeHtml(c.prerequisite)}`);
    if (c.cost) metaParts.push(`コスト: ${escapeHtml(c.cost)}`);
    if (icons.length) metaParts.push(icons.join(" / "));

    const descHtml = c.description ? `<div class="card-desc">${escapeHtml(c.description)}</div>` : "";
    const tag = interactive ? "button" : "div";
    const attrs = interactive
      ? `type="button" data-select-kind="${kindClass}" data-card-id="${cardId}"`
      : "";

    return `
      <${tag} class="card-item ${kindClass} ${selected ? "selected" : ""} ${interactive ? "" : "readonly"}" ${attrs}>
        <div class="card-top">
          <div class="card-title-group">
            <span class="card-name-ja">${escapeHtml(c.nameJa)}</span>
            <span class="card-name-en">#${c.id} ${escapeHtml(c.nameEn)}</span>
          </div>
          <div class="card-badges">
            ${badgeLabel ? `<span class="badge pick">${escapeHtml(badgeLabel)}</span>` : ""}
            <span class="badge deck-${escapeHtml(c.deck)}">${escapeHtml(c.deck)}</span>
            ${c.basePoints !== 0 ? `<span class="badge vp">${c.basePoints > 0 ? "+" : ""}${c.basePoints}点</span>` : ""}
          </div>
        </div>
        ${metaParts.length ? `<div class="card-meta">${metaParts.map((m) => `<span>${m}</span>`).join("")}</div>` : ""}
        ${descHtml}
      </${tag}>
    `;
  }

  function renderLobby() {
    const presetButtons = Object.entries(TIME_PRESETS)
      .map(
        ([k, v]) =>
          `<button type="button" class="preset-btn ${state.preset === k ? "active" : ""}" data-preset="${k}">${escapeHtml(v.label)}</button>`
      )
      .join("");

    const customHtml =
      state.preset === "custom"
        ? state.customClocks
            .map(
              (cfg, idx) => `
              <div class="clock-config-row">
                <span>${escapeHtml(state.names[idx] || `プレイヤー${idx + 1}`)}</span>
                <label>分 <input class="compact" type="number" min="0" max="180" value="${cfg.initialMin}" data-clock-min="${idx}"></label>
                <label>+秒 <input class="compact" type="number" min="0" max="300" value="${cfg.incrementSec}" data-clock-inc="${idx}"></label>
              </div>`
            )
            .join("")
        : "";

    appEl.innerHTML = `
      <div class="container">
        <header class="lobby-header">
          <img class="lobby-logo" src="/icon.svg" alt="Agricola" />
          <h1>アグリコラ 5人戦ドラフト</h1>
          <p>旧版 E/I/K 全308枚対応・席順ランダム・持ち時間設定付き試遊版</p>
        </header>

        <section class="panel">
          <h2 class="panel-title">参加プレイヤー（開始時に席順をランダム決定）</h2>
          ${state.names
            .map(
              (name, i) => `
              <div class="field-row">
                <span class="field-label">参加者${i + 1}</span>
                <input type="text" value="${escapeHtml(name)}" data-player-name="${i}" maxlength="16" placeholder="名前" />
              </div>`
            )
            .join("")}
        </section>

        <section class="panel">
          <h2 class="panel-title">持ち時間設定（フィッシャー加算）</h2>
          <div class="preset-group">${presetButtons}</div>
          ${customHtml}
          <p class="hint">ドラフト中は未選択のプレイヤーの時計がカウントダウンし、選択確定ごとに加算秒が足されます。</p>
        </section>

        <section class="panel">
          <h2 class="panel-title">ゲームオプション</h2>
          <div class="field-row">
            <span class="field-label">シード</span>
            <input type="number" id="seed-input" value="${escapeHtml(state.seed)}" placeholder="空欄ならランダム" min="1" />
          </div>
          <label class="toggle-row" style="margin-top:10px">
            <span>ローカル試遊モード（1台で5席を切替可能）</span>
            <input type="checkbox" id="demo-toggle" ${state.demoMode ? "checked" : ""} />
          </label>
        </section>

        <button type="button" class="btn btn-primary" id="create-room-btn">席順を決めて7枚ドラフト開始</button>
        <p class="hint" style="text-align:center;margin-top:10px">
          登録カード: ${state.cardsById.size}枚 / 効果テキスト: ${state.hasLocalText ? "ローカル参照ON" : "メタデータ表示のみ"}
        </p>
      </div>
    `;

    appEl.querySelectorAll("[data-player-name]").forEach((input) => {
      input.oninput = () => {
        const i = Number(input.getAttribute("data-player-name"));
        state.names[i] = input.value;
      };
    });
    appEl.querySelectorAll("[data-preset]").forEach((btn) => {
      btn.onclick = () => {
        state.preset = btn.getAttribute("data-preset");
        render();
      };
    });
    appEl.querySelectorAll("[data-clock-min]").forEach((input) => {
      input.onchange = () => {
        state.customClocks[Number(input.getAttribute("data-clock-min"))].initialMin = Math.max(0, Number(input.value) || 0);
      };
    });
    appEl.querySelectorAll("[data-clock-inc]").forEach((input) => {
      input.onchange = () => {
        state.customClocks[Number(input.getAttribute("data-clock-inc"))].incrementSec = Math.max(0, Number(input.value) || 0);
      };
    });
    document.getElementById("seed-input").oninput = (e) => {
      state.seed = e.target.value;
    };
    document.getElementById("demo-toggle").onchange = (e) => {
      state.demoMode = e.target.checked;
    };
    document.getElementById("create-room-btn").onclick = createRoom;
  }

  function renderRoom() {
    const r = state.room;
    const isDraft = r.phaseKind === "draft";
    const draftRound = isDraft ? r.phaseValue : 7;
    const pv = r.privateHand;
    const pubPlayers = r.publicView.playerViews;
    const alreadyPicked = isDraft && pv.draftPicked;
    const myName = r.seatNames[state.seat];

    const clocksHtml = r.clocks
      .map((clk, idx) => {
        const ppv = pubPlayers[idx];
        const picked = isDraft && ppv.draftPicked;
        const ms = liveRemainingMs(clk);
        const statusText = isDraft ? (picked ? "済" : "選択中") : `手札${ppv.handOccupationCount}+${ppv.handMinorCount}`;
        return `
          <div class="seat-chip ${idx === state.seat ? "current" : ""} ${picked ? "picked" : ""} ${r.demoMode ? "clickable" : ""}" data-switch-seat="${idx}">
            <div class="seat-chip-name">${idx + 1}:${escapeHtml(r.seatNames[idx])}</div>
            <div class="seat-chip-time ${r.timeEnabled && ms < 120000 ? "low" : ""}" data-clock-seat="${idx}">
              ${r.timeEnabled ? formatClock(ms) : "∞"}
            </div>
            <div class="seat-chip-status">${statusText}</div>
          </div>
        `;
      })
      .join("");

    let bodyHtml = "";
    if (!isDraft) {
      bodyHtml += `
        <div class="banner">
          <strong>ドラフト完了！ラウンド1開始準備ができました</strong>
          全員が職業7枚・小さい進歩7枚を確定し、余りの小さい進歩は山札へ格納済みです（試遊版 Step 2-1 はここまで）。
        </div>
      `;
    } else if (alreadyPicked) {
      const waiting = pubPlayers.filter((p) => !p.draftPicked).length;
      bodyHtml += `
        <div class="banner">
          <strong>${escapeHtml(myName)} の選択は確定済みです</strong>
          他家 ${waiting}人 の選択待ちです（${r.demoMode ? "上部の席タブで他家視点へ切替できます" : "全員確定すると自動で次の巡へ進みます"}）。
        </div>
      `;
    }

    if (state.tab === "occ") {
      bodyHtml += pv.draftOccPack.length
        ? `<div class="card-list">${pv.draftOccPack
            .map((cid) =>
              renderCard(cid, "occ", state.selectedOcc === cid, isDraft && !alreadyPicked, state.selectedOcc === cid ? "選択中" : "")
            )
            .join("")}</div>`
        : `<div class="empty-state">現在のドラフトパックに職業カードはありません</div>`;
    } else if (state.tab === "minor") {
      bodyHtml += pv.draftMinorPack.length
        ? `<div class="card-list">${pv.draftMinorPack
            .map((cid) =>
              renderCard(cid, "minor", state.selectedMinor === cid, isDraft && !alreadyPicked, state.selectedMinor === cid ? "選択中" : "")
            )
            .join("")}</div>`
        : `<div class="empty-state">現在のドラフトパックに小さい進歩カードはありません</div>`;
    } else if (state.tab === "hand") {
      const occs = pv.handOccupations;
      const mins = pv.handMinors;
      bodyHtml += `<div class="section-label">獲得済みの職業（${occs.length}/7）</div>`;
      bodyHtml += occs.length
        ? `<div class="card-list">${occs.map((cid) => renderCard(cid, "occ", false, false)).join("")}</div>`
        : `<div class="empty-state">まだ獲得していません</div>`;
      bodyHtml += `<div class="section-label">獲得済みの小さい進歩（${mins.length}/7）</div>`;
      bodyHtml += mins.length
        ? `<div class="card-list">${mins.map((cid) => renderCard(cid, "minor", false, false)).join("")}</div>`
        : `<div class="empty-state">まだ獲得していません</div>`;
    } else {
      bodyHtml += `<div class="table-list">${r.seatNames
        .map((nm, idx) => {
          const ppv = pubPlayers[idx];
          const clk = r.clocks[idx];
          const ms = liveRemainingMs(clk);
          return `
            <div class="table-seat-card">
              <div>
                <div><strong>席${idx + 1}: ${escapeHtml(nm)}</strong> ${idx === 0 ? '<span class="badge vp">スタP（食料2）</span>' : '<span class="badge">食料3</span>'}</div>
                <div class="hint">手札: 職業${ppv.handOccupationCount}枚 / 小進歩${ppv.handMinorCount}枚 / 残りパック: ${ppv.draftOccCount}+${ppv.draftMinorCount}枚</div>
              </div>
              <div style="text-align:right">
                <div style="font-weight:700;font-variant-numeric:tabular-nums" data-clock-seat="${idx}">${r.timeEnabled ? formatClock(ms) : "∞"}</div>
                <div class="hint">${isDraft ? (ppv.draftPicked ? "選択済み" : "思考中") : "準備完了"}</div>
              </div>
            </div>
          `;
        })
        .join("")}</div>
        <p class="hint" style="margin-top:10px">
          シード: ${escapeHtml(r.seed)} / 残りパックは全員確定後に左隣（席1→2→3→4→5→1）へ渡ります。
        </p>`;
    }

    const selOccName = state.selectedOcc !== null ? state.cardsById.get(state.selectedOcc)?.nameJa || `#${state.selectedOcc}` : "未選択";
    const selMinName = state.selectedMinor !== null ? state.cardsById.get(state.selectedMinor)?.nameJa || `#${state.selectedMinor}` : "未選択";
    const canSubmit = isDraft && !alreadyPicked && state.selectedOcc !== null && state.selectedMinor !== null && !state.submitting;

    appEl.innerHTML = `
      <header class="room-header">
        <div class="room-header-inner">
          <div class="header-top">
            <span class="phase-badge ${!isDraft ? "complete" : ""}">
              ${isDraft ? `ドラフト ${draftRound}/6巡（7枚目は自動）` : "ドラフト完了（R1準備OK）"}
            </span>
            <div class="header-actions">
              <button type="button" class="btn btn-secondary" id="share-btn">招待</button>
              <button type="button" class="btn btn-secondary" id="lobby-btn">ロビー</button>
            </div>
          </div>
          <div class="clocks-strip">${clocksHtml}</div>
        </div>
      </header>

      <main class="room-main">
        <div class="tabs">
          <button type="button" class="tab-btn ${state.tab === "occ" ? "active" : ""}" data-tab="occ">職業 (${pv.draftOccPack.length})</button>
          <button type="button" class="tab-btn ${state.tab === "minor" ? "active" : ""}" data-tab="minor">小進歩 (${pv.draftMinorPack.length})</button>
          <button type="button" class="tab-btn ${state.tab === "hand" ? "active" : ""}" data-tab="hand">獲得 (${pv.handOccupations.length + pv.handMinors.length})</button>
          <button type="button" class="tab-btn ${state.tab === "table" ? "active" : ""}" data-tab="table">卓状況</button>
        </div>
        ${bodyHtml}
      </main>

      ${
        isDraft
          ? `
      <footer class="bottom-bar">
        <div class="bottom-bar-inner">
          <div class="selection-summary">
            <div class="sel-pill occ ${state.selectedOcc !== null ? "ready" : ""}">職: ${escapeHtml(selOccName)}</div>
            <div class="sel-pill minor ${state.selectedMinor !== null ? "ready" : ""}">進: ${escapeHtml(selMinName)}</div>
          </div>
          <button type="button" class="btn btn-primary" id="confirm-pick-btn" ${canSubmit ? "" : "disabled"}>
            ${alreadyPicked ? "選択確定済み（他家待ち）" : state.submitting ? "送信中..." : "この2枚で確定"}
          </button>
        </div>
      </footer>`
          : ""
      }
    `;

    document.getElementById("share-btn").onclick = openShareModal;
    document.getElementById("lobby-btn").onclick = () => {
      if (state.sse) {
        state.sse.close();
        state.sse = null;
      }
      state.roomId = null;
      state.room = null;
      state.screen = "lobby";
      saveUrlParams();
      render();
    };
    appEl.querySelectorAll("[data-tab]").forEach((btn) => {
      btn.onclick = () => {
        state.tab = btn.getAttribute("data-tab");
        render();
      };
    });
    if (r.demoMode) {
      appEl.querySelectorAll("[data-switch-seat]").forEach((chip) => {
        chip.onclick = () => switchSeat(Number(chip.getAttribute("data-switch-seat")));
      });
    }
    appEl.querySelectorAll("[data-select-kind]").forEach((btn) => {
      btn.onclick = () => {
        const kind = btn.getAttribute("data-select-kind");
        const cid = Number(btn.getAttribute("data-card-id"));
        if (kind === "occ") {
          state.selectedOcc = state.selectedOcc === cid ? null : cid;
          if (state.selectedOcc !== null && state.selectedMinor === null) {
            state.tab = "minor";
          }
        } else {
          state.selectedMinor = state.selectedMinor === cid ? null : cid;
        }
        render();
      };
    });
    const confirmBtn = document.getElementById("confirm-pick-btn");
    if (confirmBtn) confirmBtn.onclick = submitPick;
  }

  function render() {
    if (state.screen === "room" && state.room) renderRoom();
    else renderLobby();
  }

  async function boot() {
    if ("serviceWorker" in navigator) {
      navigator.serviceWorker.register("/sw.js").catch(() => {});
    }
    await loadCards();
    startClockTicker();

    const q = new URLSearchParams(location.search);
    const room = q.get("room");
    if (room) {
      state.roomId = room;
      state.seat = Number(q.get("seat") || "0");
      state.token = q.get("token");
      await fetchRoom(true);
      if (state.room) connectSse();
    } else {
      render();
    }
  }

  boot();
})();
