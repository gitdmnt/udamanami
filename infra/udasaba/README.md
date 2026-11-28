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
| `model` | `provider/id`。`anthropic/...` か `openai/...` だけを受け付ける |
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
```

手元のファイルから流すときは次のようにする（値は画面に出ない）。

```sh
sed -n 's/^DISCORD_TOKEN=//p' app/deploy/udamanami.env | ssh udasaba-ai '~/.local/bin/manami set-key discord-bot-1'
```

入れたあとはサービスを再起動する。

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

`main` への push で GitHub Actions が GCE の VM を作り直すと旧まなみが起きるので、切り替えのあとはそのワークフローを止める。
