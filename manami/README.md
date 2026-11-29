# まなみ（manami）

Discord ボット「うだまなみ」。ioti-core の上に載せたホストで、Discord の入口は ioti-discord、会話と記憶とツールは core、`!` コマンドと代筆はこのクレートが持つ。
ioti-core は GitHub（gitdmnt/ioti-core）の固定したコミットを git 依存で使う。

```sh
cd manami
cargo build
cargo test
```

配置と運用（udasaba での動かし方、設定、ログ）は [`../infra/udasaba/README.md`](../infra/udasaba/README.md) にある。

## コマンド

| コマンド | 働き |
| --- | --- |
| `manami`、`manami run` | データディレクトリを開き、止められるまで動く |
| `manami set-key discord-bot-1` | Discord のボットのトークンを標準入力から読み、`auth.json` に入れる |
| `manami login <codex\|antigravity-cli\|anthropic>` | サブスクリプションでログインする |

データディレクトリは `$MANAMI_DATA_DIR`、なければ `$XDG_DATA_HOME/udamanami`、なければ `~/.local/share/udamanami`。
`harness.db`、`auth.json`（0600）、`config.json`、`SOUL.md` が入る。

## 画像をDiscordに添付する

`image_generate` は画像をターンのツール出力へ保存し、まなみの返信時に Discord の添付として自動投稿する。まなみがワークスペース内で PNG、JPEG、GIF、WebP を生成・編集した場合も、最終回答に `![説明](相対パス)` と書くと同じように添付される。

- 添付対象はワークスペースまたは当該ターンのツール出力配下の画像だけ。外部URLとワークスペース外のパスは投稿しない。
- Discord 側では1メッセージ当たり最大10件、各ファイルは最大8 MiBに収める。大きな画像は送信前に縮小・再エンコードする。
- `image_generate` を使うには `roles.image.model` に画像生成対応モデルを設定する。設定例は ChatGPT 購読で使える `openai-codex/gpt-image-2` を設定している。画像生成を使わない運用では、このロールとツールを外せる。
- `config.json` に既に `tools` を指定している運用では、`image_generate` と、ワークスペースで画像を作る場合は `read`、`write`、`edit`、`bash` を追加する。設定例はこれらを既定で有効にしている。

## モデルとログイン

`config.json` の `model` は `provider/id`。選べる provider は次の3つで、どれもサブスクリプションのログインで使う。API キーは使わない（`manami set-key openai` と `manami set-key anthropic` は廃止した）。

| provider | 使うもの | ログイン |
| --- | --- | --- |
| `openai-codex` | ChatGPT の購読 | `manami login codex` |
| `antigravity-cli` | Google のアカウント（Antigravity CLI） | `manami login antigravity-cli` |
| `anthropic` | Claude Pro/Max の購読 | `manami login anthropic` |

`openai/...` を書いた `config.json` は、起動のときに理由を示して止まる。
`auth.json` に残った古い API キーは読まず、起動のときに消す。

### Discord から切り替える（`/model`、`/effort`）

まなみ自身のモデルと effort（`config.json` の `model` と `effort`、主の会話のターンが使うもの）は、Discord のスラッシュコマンドで切り替える。
誰でも使える（許可はロールの判定だけ）。引数なしで実行すると、いまの値を答える。

| コマンド | 選べるもの |
| --- | --- |
| `/model` | `luna`（`openai-codex/gpt-5.6-luna`）、`terra`（`openai-codex/gpt-5.6-terra`）、`hydrogen`（`antigravity-cli/gemini-4-hydrogen`）、`neon`（`antigravity-cli/gemini-4-neon`） |
| `/effort` | いまのモデルが受け付ける値（router のカタログどおり。Codex は `off`、`low`、`medium`、`high`、`xhigh`、`max`、Antigravity は `low` から `xhigh` まで） |

- 変更は `config.json` の `model` と `effort` だけを書き換えて保存し、再起動なしで次のターンから効く。再起動しても残る。
- Discord が出す `/effort` の選択肢は起動のときに固定されるので、4つのモデルが受け付ける値をすべて並べる。いまのモデルが受け付けない値は、実行のときに断って、選べる値を答える。
- `/model` でモデルを変えたとき、いまの effort が新しいモデルで無効なら、新しいモデルの既定に戻す（カタログの既定があればそれ、なければ `medium`）。
- その provider のログインがまだのモデルは選べない。断って、実行する `manami login codex` か `manami login antigravity-cli` を答える。ログインしたあとはサービスを再起動する。
- `config.json` の `model` を、ログインしていない provider のまま起動すると、そのモデルのターンは失敗する（起動のログに `manami login` の案内が出る）。

ログインは画面のない ssh 先でも通る。URL が標準出力に出るので、手元のブラウザで開き、戻ってきた値を端末に貼る。
どれも、終わったらサービスを再起動する（`systemctl --user restart manami`）。動いているサービスは `auth.json` を起動のときにしか読まない。

### Claude（anthropic）

1. ssh 先で `manami login anthropic` を実行する。ポートを転送できるなら `ssh -t -L 54545:localhost:54545 <ホスト> manami login anthropic` にする。
2. 表示された URL を手元のブラウザで開き、Claude のアカウントでログインして許可する。
3. 転送してあれば、ブラウザが `localhost:54545` に戻ってきて、ログインが自動で終わる。
4. 転送していないときは、ブラウザに表示されるコード、またはアドレスバーの URL（`http://localhost:54545/callback?code=...`）をまるごとコピーして、端末の `:` の待ち受けに貼って Enter を押す。

### Codex（openai-codex）

ChatGPT のログインは `localhost:1455` にだけ戻ってくる。`ssh -t -L 1455:localhost:1455 <ホスト> manami login codex` で転送すれば自動で終わる。
転送しないときは、ブラウザがエラーページを出したあとのアドレス（`http://localhost:1455/auth/callback?code=...`）をまるごと貼る。

### Antigravity CLI

`manami login antigravity-cli` を実行し、表示された URL でログインして、最後に出るコード（またはその URL）を貼る。
agy のバイナリは初回に router が `~/.ioti/antigravity-cli/bin` に取ってくる。
