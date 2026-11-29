# udasaba でまなみを動かす

ioti-core の上で動くまなみ（`manami/`）を、udasaba（自宅の Debian 13 のサーバー）の `ai` アカウントで、systemd のユーザーサービスとして動かす。
設計は ioti-core の `docs/design-multi-speaker.md` の P11 に従う。

## 構成

| もの | 場所（udasaba の `ai` のホーム） |
| --- | --- |
| 実行ファイル | `~/.local/bin/manami` |
| ユニット | `~/.config/systemd/user/manami.service`（`manami.service` の写し） |
| データ | `~/.local/share/udamanami/`（`harness.db`、`config.json`、`SOUL.md`、`auth.json`） |
| 資格情報 | `~/.local/share/udamanami/auth.json`（権限 0600。macOS 以外では Keychain を使わない） |
| ビルド用のソース | `~/src/udamanami` と `~/src/ioti-core`（隣り合わせに置く） |

`ai` アカウントは linger が有効なので、ログインしていなくてもサービスは動き続ける。

## 配置と更新

main に変更が入ると、`.github/workflows/deploy.yml` が udasaba の self-hosted runner（ラベル `udasaba`）で自動に deploy する。
trigger は main への push と、手で動かす `workflow_dispatch` だけにしてある。公開リポジトリなので `pull_request` 系は使わない。
runner は `ai` アカウントで動かし、linger を有効にしておく（`systemctl --user` と rootless の podman を使うため）。

ジョブは udamanami を checkout し、ioti-core を `infra/udasaba/ioti-core.rev` の版で、リポジトリの隣（`manami/Cargo.toml` の `../../ioti-core` の指す場所）に取得してから、`infra/udasaba/deploy-local.sh` を実行する。
`deploy-local.sh` は rootless の podman で Rust の公式イメージ（Debian 13 版）の中でビルドし、実行ファイルとユニットを置いてサービスを再起動し、起動のログを出す。
udasaba にはツールチェーンを入れない。
cargo のレジストリは podman のボリューム `manami-cargo` に、ビルドの成果物は checkout 先の `manami/target` に残るので、2回目からのビルドは速い。
タスクの cargo ツールも既定のビルドイメージ `docker.io/library/rust:1-trixie` を使うため、専用イメージのビルドは不要。`IMAGE` を変更して配置する場合は、この公式イメージもサービスの実行ユーザーが取得できるようにする。タスク用のキャッシュは deploy 用とは別の Podman ボリュームに保存する。詳細は `manami/README.md` を参照。
`config.json` は、ないときだけ `config.example.json` から作る。
runner のサービスにはログインのセッションがないので、`deploy-local.sh` が `XDG_RUNTIME_DIR`（`/run/user/<uid>`）と `DBUS_SESSION_BUS_ADDRESS` を補う。

### ioti-core の版

ioti-core の版は `infra/udasaba/ioti-core.rev` に、コミットの SHA を1行で書いて固定する。
ioti-core を更新して deploy するときは、ioti-core の変更を main に入れたあと、このリポジトリで `ioti-core.rev` をその SHA に書き換える PR を出す。
その PR が main に入ると deploy が走る。ioti-core 側の push では deploy は走らない。

### Mac から手で送る

runner を通さずに試すときは、Mac で、このリポジトリと ioti-core が隣り合わせにある状態（`~/programs/udamanami` と `~/programs/ioti-core`、手元の版がそのまま使われる）から実行する。

```sh
infra/udasaba/deploy.sh
```

ソースを tar で `~/src` に送り（udasaba には rsync がない）、ssh で udasaba 上の `deploy-local.sh` を動かす。
`deploy-local.sh` は udasaba 上で直接動かしてもよい（リポジトリと ioti-core が隣り合わせにあること）。

## 設定

`~/.local/share/udamanami/config.json` に置く。秘密の値は入れない。

| 項目 | 意味 |
| --- | --- |
| `model` | `provider/id`。provider は `openai-codex`、`antigravity-cli`、`anthropic` のどれか（下の「モデルの指定」） |
| `effort` | 推論の強さ（`off`、`low`、`medium`、`high` など）。省略で指定なし。`model` と `effort` は Discord の `/model` と `/effort` でも切り替えられ、`config.json` に保存される（[`manami/README.md`](../../manami/README.md)） |
| `roles` | 裏方の呼び出し（`smol`、`judge` など）のモデル。省略で `model` を使う |
| `tools` | core の選べるツール（ファイル、シェル、ウェブ、画像）のうち使わせるもの。既定は `web_search` と `web_fetch` |
| `default_channel` | `!channel` で代筆先を決めていない人の代筆先 |
| `debug_channel` | 起動のあいさつを送るチャンネル |
| `discord` | ioti-discord の設定（`guilds`、`default_mode`、`channels` など）。起動のたびに DB に書く |

人物像は `~/.local/share/udamanami/SOUL.md` にある。初回の起動で `manami/SOUL.md` から作り、その後は上書きしない。

## 資格情報

モデルの資格情報は、サブスクリプションのログインだけで入れる（API キーは使わない。`manami set-key openai` と `manami set-key anthropic` は廃止した）。
Discord のボットのトークンだけは、標準入力から読んで `auth.json` に入れる。引数に書かないので、シェルの履歴にもログにも残らない。

```sh
ssh -t udasaba-ai '~/.local/bin/manami set-key discord-bot-1'   # Discord のボットのトークン
ssh udasaba-ai 'systemctl --user restart manami'
```

手元のファイルから流すときは次のようにする（値は画面に出ない）。

```sh
ssh udasaba-ai '~/.local/bin/manami set-key discord-bot-1' < <(sed -n 's/^DISCORD_TOKEN=//p' 手元のenvファイル)
```

入れたあとはサービスを再起動する。
動いているサービスは `auth.json` を起動のときにしか読まないので、再起動しないと新しい資格情報を使わない。
`auth.json` に昔の API キー（`anthropic`、`openai`）が残っていても読まない。起動のときに `auth.json` から消す（同じ provider のログインは残る）。

## サブスクリプションでのログイン

ChatGPT（Codex）、Antigravity CLI（Google のアカウント）、Claude（Pro/Max）の3つでログインする。
得た資格情報はリフレッシュトークンと一緒に同じ `auth.json`（0600）に入り、期限が近づくとサービスが自分で更新して書き戻す。

### Codex

ChatGPT のログインは `localhost:1455` にしか戻ってこないので、Mac のブラウザから udasaba に届くようにポートを転送する。

```sh
ssh -t -L 1455:localhost:1455 udasaba-ai '~/.local/bin/manami login codex && systemctl --user restart manami'
```

表示された URL を Mac のブラウザで開いてログインすると、転送を通ってログインが終わる。
Mac で 1455 番を別のもの（ioti のアプリのログインなど）が使っていて転送できないときは、`-L` なしで実行し、ログインのあとにブラウザが開けなかったページのアドレス（`http://localhost:1455/auth/callback?code=...`）をまるごと貼る。

### Antigravity CLI

```sh
ssh -t udasaba-ai '~/.local/bin/manami login antigravity-cli && systemctl --user restart manami'
```

表示された URL を Mac のブラウザで開いてログインし、最後に表示されるコード（またはその URL）を貼る。
Antigravity CLI のモデルは、要求のたびに agy のバイナリを子プロセスで動かす。
agy は初回に router が `~/.ioti/antigravity-cli/bin/<版>/agy` に自分で取ってくる（その後は 1 日ごとに新しい版を確かめる）ので、手で入れなくてよい。
別の場所の agy を使うときは、ユニットに `Environment=PI_AGY_PATH=/path/to/agy` を足す。

### Claude（anthropic）

```sh
ssh -t -L 54545:localhost:54545 udasaba-ai '~/.local/bin/manami login anthropic && systemctl --user restart manami'
```

表示された URL を Mac のブラウザで開き、Claude のアカウントでログインして許可する。
ポートを転送してあれば、ブラウザが `localhost:54545` に戻ってきてログインが終わる。
転送できないとき（`-L` なしで実行したときも）は、ブラウザに表示されるコード、またはアドレスバーの URL（`http://localhost:54545/callback?code=...`）をまるごと端末に貼って Enter を押す。

### モデルの指定

`config.json` の `model` は `provider/id` で書き、provider は次の3つから選ぶ。

| provider | 資格情報 | 例 |
| --- | --- | --- |
| `openai-codex` | `manami login codex` | `openai-codex/gpt-5.6-luna` |
| `antigravity-cli` | `manami login antigravity-cli` | `antigravity-cli/gemini-3.8-flash` |
| `anthropic`（Claude の購読。API キーでは使わない） | `manami login anthropic` | `anthropic/claude-sonnet-4-6` |

使えるモデルの id は ioti-core の `router/catalog.json`（`antigravity-cli` は `router/src/antigravity_cli.rs` の `models`）にある。
`model` を書き換えたらサービスを再起動する。資格情報がないと、起動のログに `no credential for ...` と入れ方が出る。
`openai/...` のように選べなくなった provider を書くと、起動のときに理由と代わりの書き方（`openai-codex/...`）を示して止まる。

## 再起動とログ

```sh
ssh udasaba-ai 'systemctl --user restart manami'
ssh udasaba-ai 'systemctl --user status manami'
ssh udasaba-ai 'journalctl --user -u manami -f'
```

起動すると `core open: ...` が、Discord に繋がると `discord: online as うだまなみ in N servers` が出る。
トークンやログインがないときは `ERROR manami: no Discord token ...` のように、足りないものと入れ方がログに出る。
落ちても 10 秒後に systemd が起こし直す。止めるときは `systemctl --user stop manami`。
