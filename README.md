# udamanami

Discord ボット「うだまなみ」の実装です。

ioti-core の上で動くホスト（`manami/`）が、Discord の入口（ioti-discord）、会話と記憶とツール（core）、
`!` コマンドと代筆を受け持ちます。
モデルは Claude（`anthropic`）、ChatGPT（`openai-codex`）、Antigravity CLI（`antigravity-cli`）の
サブスクリプションで使い、API キーは使いません。
Discord への外向き接続だけで動き、受信ポートは開けません。

## ローカルでの実行

必要なものは Rust（nightly 不要、edition 2024 が通る版）と、隣に置いた ioti-core
（`../ioti-core`）です。

```sh
cd manami
cargo build
cargo test
```

データは `$MANAMI_DATA_DIR`（なければ `~/.local/share/udamanami`）に置きます。
`config.json` は [`infra/udasaba/config.example.json`](infra/udasaba/config.example.json) を写して書きます。

```sh
manami set-key discord-bot-1    # Discord のボットのトークン
manami login anthropic          # または codex、antigravity-cli
manami
```

ログインの手順は [`manami/README.md`](manami/README.md) を参照してください。

## 画像の投稿

まなみは `image_generate` で生成した画像、またはワークスペース内で作成した PNG、JPEG、GIF、WebP を Discord の返信に添付できる。ワークスペース上の画像は、最終回答で `![説明](相対パス)` と示すことで添付対象になる。設定と制限は [`manami/README.md`](manami/README.md#画像をdiscordに添付する) を参照。

## デプロイ

udasaba（自宅の Debian サーバー）の systemd ユーザーサービスとして動かします。
手順は [`infra/udasaba/README.md`](infra/udasaba/README.md) を参照してください。

## ほかのもの

- `workers/`: Cloudflare Workers（D1、Vectorize）。
- `shared/`: workers と共有する型。
