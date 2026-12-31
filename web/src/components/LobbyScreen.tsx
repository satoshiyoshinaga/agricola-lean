import { useState } from "react";
import type { User } from "firebase/auth";
import type { CreateRoomInput } from "../api/client";

type PresetKey = "unlimited" | "fast" | "standard" | "custom" | "async";

const PRESETS: Record<PresetKey, { label: string }> = {
  unlimited: { label: "無制限" },
  fast: { label: "各20分 +15秒" },
  standard: { label: "各30分 +30秒" },
  custom: { label: "個別設定" },
  async: { label: "非同期（手番期限）" },
};

interface LobbyScreenProps {
  cardCount: number;
  hasLocalText: boolean;
  authMode: "dev" | "firebase";
  authUser: User | null;
  authBusy: boolean;
  creating: boolean;
  onGoogleSignIn: () => void;
  onSignOut: () => void;
  onCreate: (input: CreateRoomInput) => void;
}

export function LobbyScreen({
  cardCount,
  hasLocalText,
  authMode,
  authUser,
  authBusy,
  creating,
  onGoogleSignIn,
  onSignOut,
  onCreate,
}: LobbyScreenProps) {
  const [createMode, setCreateMode] = useState<"lobby" | "instant">("lobby");
  const [hostName, setHostName] = useState("ホスト");
  const [names, setNames] = useState([
    "プレイヤー1",
    "プレイヤー2",
    "プレイヤー3",
    "プレイヤー4",
    "プレイヤー5",
  ]);
  const [withCards, setWithCards] = useState(true);
  const [preset, setPreset] = useState<PresetKey>("fast");
  const [customClocks, setCustomClocks] = useState(
    Array.from({ length: 5 }, () => ({ initialMin: 20, incrementSec: 15 }))
  );
  const [asyncHours, setAsyncHours] = useState(24);
  const [seed, setSeed] = useState("");
  const [demoMode, setDemoMode] = useState(authMode === "dev");

  const isHostAuthed = authMode === "dev" || (authUser !== null && !authUser.isAnonymous);

  function submit() {
    let timeEnabled = true;
    let clockMode: "realtime" | "async" = "realtime";
    let perPlayer = Array.from({ length: 5 }, () => ({ initialSec: 1200, incrementSec: 15 }));

    if (preset === "unlimited") {
      timeEnabled = false;
    } else if (preset === "fast") {
      perPlayer = Array.from({ length: 5 }, () => ({ initialSec: 20 * 60, incrementSec: 15 }));
    } else if (preset === "standard") {
      perPlayer = Array.from({ length: 5 }, () => ({ initialSec: 30 * 60, incrementSec: 30 }));
    } else if (preset === "custom") {
      perPlayer = customClocks.map((c) => ({
        initialSec: Math.max(0, Number(c.initialMin) || 0) * 60,
        incrementSec: Math.max(0, Number(c.incrementSec) || 0),
      }));
    } else if (preset === "async") {
      clockMode = "async";
    }

    const startImmediately = createMode === "instant";
    onCreate({
      hostName: hostName.trim() || "ホスト",
      playerNames: names,
      seed: seed.trim() === "" ? null : Number(seed),
      withCards,
      useDraft: withCards,
      clockMode,
      asyncTurnHours: Math.max(1, Number(asyncHours) || 24),
      timeControl: { enabled: timeEnabled, perPlayer },
      demoMode: startImmediately ? true : demoMode,
      startImmediately,
    });
  }

  return (
    <div className="container">
      <header className="lobby-header">
        <img className="lobby-logo" src="/icon.svg" alt="Agricola" />
        <h1>アグリコラ 5人戦 PWA</h1>
        <p>旧版 E/I/K 全308枚対応・席順ランダム・持ち時間／非同期対応</p>
      </header>

      {authMode === "firebase" && (
        <section className="panel">
          <h2 className="panel-title">ホスト認証（Googleログイン）</h2>
          {isHostAuthed ? (
            <div style={{ display: "flex", justifyContent: "space-between", alignItems: "center", gap: 8 }}>
              <div className="small">
                ログイン中: <strong>{authUser?.email ?? authUser?.displayName ?? authUser?.uid}</strong>
              </div>
              <button
                type="button"
                className="btn btn-secondary btn-small"
                disabled={authBusy}
                onClick={onSignOut}
              >
                ログアウト
              </button>
            </div>
          ) : (
            <>
              <p className="muted xsmall" style={{ margin: "0 0 8px" }}>
                ルーム作成はホスト（許可されたGoogleアカウント）のみ可能です。友達はログイン不要で招待URLから参加できます。
              </p>
              <button
                type="button"
                className="btn btn-primary"
                disabled={authBusy}
                onClick={onGoogleSignIn}
              >
                {authBusy ? "ログイン中..." : "Googleでログイン（ホスト用）"}
              </button>
            </>
          )}
        </section>
      )}

      <section className="panel">
        <h2 className="panel-title">ルーム作成方式</h2>
        <div className="btn-row">
          <button
            type="button"
            className={`preset-btn ${createMode === "lobby" ? "active" : ""}`}
            onClick={() => setCreateMode("lobby")}
          >
            グループ招待
          </button>
          <button
            type="button"
            className={`preset-btn ${createMode === "instant" ? "active" : ""}`}
            onClick={() => setCreateMode("instant")}
          >
            1台で試遊（即開始）
          </button>
        </div>
        <p className="muted xsmall" style={{ margin: "6px 0 0" }}>
          {createMode === "lobby"
            ? "共通の招待リンク1本を発行し、5人が着席してから席順シャッフルして開始します。"
            : "5人分の名前を入力してそのまま1台で操作・確認できる即時開始モードです。"}
        </p>
      </section>

      <section className="panel">
        <h2 className="panel-title">ゲームモード</h2>
        <div className="btn-row">
          <button
            type="button"
            className={`preset-btn ${withCards ? "active" : ""}`}
            onClick={() => setWithCards(true)}
          >
            E/I/K 7枚ドラフト
          </button>
          <button
            type="button"
            className={`preset-btn ${!withCards ? "active" : ""}`}
            onClick={() => setWithCards(false)}
          >
            カードなし即本戦
          </button>
        </div>
        <p className="muted xsmall" style={{ margin: "6px 0 0" }}>
          {withCards
            ? "各5人に職業7・小進歩7を配布して左隣ドラフト（7枚目は自動確定）後にR1開始"
            : "ドラフトをスキップして大進歩10枚のみの5人戦R1をすぐ開始します"}
        </p>
      </section>

      {createMode === "lobby" ? (
        <section className="panel">
          <h2 className="panel-title">ホスト表示名</h2>
          <div className="field-row">
            <label className="field-label" htmlFor="host-name">
              ホスト名
            </label>
            <input
              id="host-name"
              name="hostName"
              type="text"
              value={hostName}
              maxLength={16}
              placeholder="あなたの名前"
              onChange={(e) => setHostName(e.target.value)}
            />
          </div>
        </section>
      ) : (
        <section className="panel">
          <h2 className="panel-title">参加プレイヤー（開始時に席順をランダム決定）</h2>
          {names.map((name, i) => (
            <div className="field-row" key={i}>
              <label className="field-label" htmlFor={`player-name-${i}`}>
                参加者{i + 1}
              </label>
              <input
                id={`player-name-${i}`}
                name={`playerName${i}`}
                type="text"
                value={name}
                maxLength={16}
                placeholder="名前"
                onChange={(e) => {
                  const next = [...names];
                  next[i] = e.target.value;
                  setNames(next);
                }}
              />
            </div>
          ))}
        </section>
      )}

      <section className="panel">
        <h2 className="panel-title">持ち時間設定</h2>
        <div className="preset-group">
          {(Object.keys(PRESETS) as PresetKey[]).map((key) => (
            <button
              key={key}
              type="button"
              className={`preset-btn ${preset === key ? "active" : ""}`}
              onClick={() => setPreset(key)}
            >
              {PRESETS[key].label}
            </button>
          ))}
        </div>

        {preset === "custom" &&
          customClocks.map((cfg, idx) => (
            <div className="clock-config-row" key={idx}>
              <span>{createMode === "instant" ? names[idx] || `プレイヤー${idx + 1}` : `枠${idx + 1}`}</span>
              <label>
                分{" "}
                <input
                  id={`clock-min-${idx}`}
                  name={`clockMin${idx}`}
                  className="compact"
                  type="number"
                  min={0}
                  max={180}
                  value={cfg.initialMin}
                  onChange={(e) => {
                    const next = [...customClocks];
                    next[idx] = { ...next[idx], initialMin: Math.max(0, Number(e.target.value) || 0) };
                    setCustomClocks(next);
                  }}
                />
              </label>
              <label>
                +秒{" "}
                <input
                  id={`clock-sec-${idx}`}
                  name={`clockSec${idx}`}
                  className="compact"
                  type="number"
                  min={0}
                  max={300}
                  value={cfg.incrementSec}
                  onChange={(e) => {
                    const next = [...customClocks];
                    next[idx] = { ...next[idx], incrementSec: Math.max(0, Number(e.target.value) || 0) };
                    setCustomClocks(next);
                  }}
                />
              </label>
            </div>
          ))}

        {preset === "async" && (
          <div className="field-row">
            <label className="field-label" htmlFor="async-turn-hours">
              1手期限
            </label>
            <input
              id="async-turn-hours"
              name="asyncTurnHours"
              type="number"
              min={1}
              max={168}
              value={asyncHours}
              onChange={(e) => setAsyncHours(Math.max(1, Number(e.target.value) || 24))}
            />
            <span className="small muted">時間</span>
          </div>
        )}
      </section>

      <section className="panel">
        <h2 className="panel-title">オプション</h2>
        <div className="field-row">
          <label className="field-label" htmlFor="game-seed">
            シード
          </label>
          <input
            id="game-seed"
            name="gameSeed"
            type="number"
            min={1}
            placeholder="空欄ならランダム"
            value={seed}
            onChange={(e) => setSeed(e.target.value)}
          />
        </div>
        {createMode === "lobby" && (
          <label className="toggle-row" style={{ marginTop: 10 }}>
            <span>ローカル試遊モード（ホストが5席切替可）</span>
            <input
              id="demo-mode"
              name="demoMode"
              type="checkbox"
              checked={demoMode}
              onChange={(e) => setDemoMode(e.target.checked)}
            />
          </label>
        )}
      </section>

      <button
        type="button"
        className="btn btn-primary"
        disabled={creating || !isHostAuthed}
        onClick={submit}
      >
        {creating
          ? "作成中..."
          : createMode === "lobby"
          ? "着席ロビーを作成（グループ招待1本URL）"
          : withCards
          ? "席順を決めて7枚ドラフト開始"
          : "席順を決めて本戦R1開始"}
      </button>
      <p className="muted xsmall" style={{ textAlign: "center", marginTop: 10 }}>
        登録カード: {cardCount}枚 / 効果テキスト: {hasLocalText ? "ローカル参照ON" : "メタデータ表示のみ"}
        {" / "}認証: {authMode}
      </p>
    </div>
  );
}
