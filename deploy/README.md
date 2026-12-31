# Cloud Run + Firebase デプロイ手順（Step 2-3B）

本リポジトリは秘密鍵・プロジェクトID・公式カードテキスト（`data/eik_cards.json`）を含みません。
以下の手順で身内5人戦クローズド環境を構築します。

## 1. GCP / Firebase 準備

1. GCP プロジェクトを作成し、課金アカウントを紐付ける（予算アラート \$5 / \$10 設定推奨）。
2. 有効化する API:
   - `run.googleapis.com`
   - `artifactregistry.googleapis.com`
   - `cloudbuild.googleapis.com`
   - `firestore.googleapis.com`
   - `storage.googleapis.com`
   - `identitytoolkit.googleapis.com`
3. Firebase Console で同プロジェクトを有効化し、以下を設定:
   - **Authentication**: Sign-in method で **Google**（ホスト用）と **匿名（Anonymous）**（招待参加者用）を有効化
   - **Firestore**: `asia-northeast1`（東京）に Native モードで作成
   - **Web アプリ登録**: 表示される Firebase Config JSON（`apiKey`, `authDomain`, `projectId`, `appId`, ...）を控える

## 2. Firestore セキュリティルール反映

```bash
firebase deploy --only firestore:rules --project <PROJECT_ID>
```

（または Firebase Console の Firestore → ルールへ [firestore.rules](../firestore.rules) を貼り付けて公開）

## 3. 非公開カードテキストの GCS 配置（任意・推奨）

パブリック GitHub / Docker イメージには `data/eik_cards.json` を含めない。
公開アクセス無効（uniform bucket-level access / public access prevention）のバケットへアップロードする:

```bash
gsutil mb -l asia-northeast1 -b on --pap enforced gs://<PRIVATE_BUCKET>
gsutil cp data/eik_cards.json gs://<PRIVATE_BUCKET>/eik_cards.json
```

Cloud Run の実行サービスアカウントへ `roles/storage.objectViewer`、`roles/datastore.user` を付与する。

## 4. Cloud Run デプロイ（`min-instances=0, max-instances=1`）

Lean 4 コンパイル用に `e2-highcpu-8` で Cloud Build し、環境変数は JSON のカンマやメールアドレスの `@` による区切り衝突を避けるため `--env-vars-file`（Git 管理外の YAML）で渡します。

```bash
gcloud builds submit . \
  --project <PROJECT_ID> \
  --region asia-northeast1 \
  --machine-type e2-highcpu-8 \
  --timeout 20m \
  --tag asia-northeast1-docker.pkg.dev/<PROJECT_ID>/agricola/pwa:latest

gcloud run deploy agricola-pwa \
  --project <PROJECT_ID> \
  --region asia-northeast1 \
  --image asia-northeast1-docker.pkg.dev/<PROJECT_ID>/agricola/pwa:latest \
  --allow-unauthenticated \
  --service-account agricola-run-sa@<PROJECT_ID>.iam.gserviceaccount.com \
  --min-instances 0 \
  --max-instances 1 \
  --memory 512Mi \
  --cpu 1 \
  --timeout 60 \
  --env-vars-file /path/to/cloudrun_env.yaml
```

※ デプロイ後に表示された `https://<SERVICE>.run.app` を Firebase Console → Authentication → Settings → **承認済みドメイン** に追加する（ホストの Google ログインに必須）。

## 5. ローカル検証時のモード

環境変数未指定のローカル実行では外部ライブラリ不要で動作する:

```bash
python3 server/app.py --host 127.0.0.1 --port 8787
# 既定値: AUTH_MODE=dev, STORAGE_MODE=memory
```
