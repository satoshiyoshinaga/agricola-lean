import { useMemo, useState } from "react";

function detectInAppBrowser(): string | null {
  if (typeof navigator === "undefined") return null;
  const ua = navigator.userAgent || "";
  if (/Line\//i.test(ua)) return "LINE";
  if (/Twitter/i.test(ua)) return "X";
  if (/Instagram/i.test(ua)) return "Instagram";
  if (/FBAN|FBAV/i.test(ua)) return "Facebook";
  return null;
}

export function InAppBrowserBanner() {
  const appName = useMemo(() => detectInAppBrowser(), []);
  const [dismissed, setDismissed] = useState(false);

  if (!appName || dismissed) return null;

  return (
    <div
      className="banner warn"
      style={{
        margin: "8px 10px 0",
        display: "flex",
        alignItems: "flex-start",
        justifyContent: "space-between",
        gap: 8,
        fontSize: "0.78rem",
      }}
    >
      <div>
        <strong>{appName} アプリ内ブラウザで開いています</strong>
        右上のメニューから Safari / Chrome で開くと画面が広く、再アクセス時も席が維持されます。
      </div>
      <button
        type="button"
        className="btn btn-secondary btn-small"
        onClick={() => setDismissed(true)}
      >
        閉じる
      </button>
    </div>
  );
}
