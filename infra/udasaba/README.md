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

Mac で、このリポジトリと ioti-core が隣り合わせにある状態（`~/programs/udamanami` と `~/programs/ioti-core`）から実行する。

```sh
infra/udasaba/deploy.sh
```

ソースを tar で `~/src` に送り（udasaba には rsync がない）、rootless の podman で Rust の公式イメージ（Debian 13 版）の中でビルドし、実行ファイルとユニットを置いてサービスを再起動する。
udasaba にはツールチェーンを入れない。
cargo のレジストリは podman のボリューム `manami-cargo` に、ビルドの成果物は `~/src/udamanami/manami/target` に残るので、2回目からのビルドは速い。
`config.json` は、ないときだけ `config.example.json` から作る。

## 設定

`~/.local/share/udamanami/config.json` に置く。秘密の値は入れない。

| 項目 | 意味 |
| --- | --- |
| `model` | `provider/id`。provider は `openai`、`anthropic`、`openai-codex`、`antigravity-cli` のどれか（下の「モデルの指定」） |
| `effort` | 推論の強さ（`off`、`low`、`medium`、`high` など）。省略で指定なし |
| `roles` | 裏方の呼び出し（`smol`、`judge` など）のモデル。省略で `model` を使う |
| `tools` | core の選べるツール（ファイル、シェル、ウェブ、画像）のうち使わせるもの。既定は `web_search` と `web_fetch` |
| `default_channel` | `!channel` で代筆先を決めていない人の代筆先 |
| `debug_channel` | 起動のあいさつを送るチャンネル |
| `discord` | ioti-discord の設定（`allowed_users`、`guilds`、`default_mode`、`channels` など）。起動のたびに DB に書く |

人物像は `~/.local/share/udamanami/SOUL.md` にある。初回の起動で `manami/SOUL.md` から作り、その後は上書きしない。

## 資格情報

標準入力から読み、`auth.json` に入れる。引数に書かないので、シェルの履歴にもログにも残らない。

```sh
ssh -t udasaba-ai '~/.local/bin/manami set-key discord-bot-1'   # Discord のボットのトークン
ssh -t udasaba-ai '~/.local/bin/manami set-key openai'          # または anthropic
ssh udasaba-ai 'systemctl --user restart manami'
```

手元のファイルから流すときは次のようにする（値は画面に出ない）。

```sh
sed -n 's/^DISCORD_TOKEN=//p' app/deploy/udamanami.env | ssh udasaba-ai '~/.local/bin/manami set-key discord-bot-1'
```

入れたあとはサービスを再起動する。
動いているサービスは `auth.json` を起動のときにしか読まないので、再起動しないと新しい資格情報を使わない。

## サブスクリプションでのログイン（Codex と Antigravity CLI）

API キーの代わりに、ChatGPT のサブスクリプション（Codex）か Antigravity CLI（Google のアカウント）でログインできる。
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

### モデルの指定

`config.json` の `model` は `provider/id` で書き、provider は次の4つから選ぶ。

| provider | 資格情報 | 例 |
| --- | --- | --- |
| `openai` | `manami set-key openai` | `openai/gpt-5.6-luna` |
| `anthropic` | `manami set-key anthropic` | `anthropic/claude-sonnet-4-6` |
| `openai-codex` | `manami login codex` | `openai-codex/gpt-5.6-luna` |
| `antigravity-cli` | `manami login antigravity-cli` | `antigravity-cli/gemini-3.8-flash` |

使えるモデルの id は ioti-core の `router/catalog.json`（`antigravity-cli` は `router/src/antigravity_cli.rs` の `models`）にある。
`model` を書き換えたらサービスを再起動する。資格情報がないと、起動のログに `no credential for ...` と入れ方が出る。

## 再起動とログ

```sh
ssh udasaba-ai 'systemctl --user restart manami'
ssh udasaba-ai 'systemctl --user status manami'
ssh udasaba-ai 'journalctl --user -u manami -f'
```

起動すると `core open: ...` が、Discord に繋がると `discord: online as うだまなみ in N servers` が出る。
トークンや API キーがないときは `ERROR manami: no Discord token ...` のように、足りないものと入れ方がログに出る。
落ちても 10 秒後に systemd が起こし直す。止めるときは `systemctl --user stop manami`。

## GCE の旧まなみとの関係

同じトークンで二つが接続すると、両方が同じ発言に返事をする。
旧まなみ（GCE の VM `udamanami-bot` のサービス `udamanami.service`）は止めてある。
戻すときは、先に udasaba のサービスを止めてから旧まなみを起こす。

```sh
ssh udasaba-ai 'systemctl --user stop manami'
gcloud compute ssh udamanami-bot --project manami-502312 --zone us-central1-a --command 'sudo systemctl start udamanami.service'
```

GCE へ自動で配置し直す GitHub Actions のワークフロー（`.github/workflows/deploy.yml`）は消した。
旧まなみをまた配置するときは、その版を git の履歴から戻す。
