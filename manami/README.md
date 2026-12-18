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

`image_generate` は画像をターンのツール出力へ保存し、返信時に Discord の添付として自動投稿する。ワークスペース内で作成または編集した PNG、JPEG、GIF、WebP も、チャンネルを含む会話の最終回答に `![説明](相対パス)` と書くと添付される。相対パスはワークスペースのルートを基準とする。

- 添付対象はワークスペースまたは当該ターンのツール出力配下の画像だけ。外部 URL とワークスペース外のパスは投稿しない。
- Discord 側では1メッセージ当たり最大10件、各ファイルは最大8 MiBに収める。大きな画像は送信前に縮小または再エンコードする。
- `image_generate` には `roles.image.model` に画像生成対応モデルを設定する。設定例は `openai-codex/gpt-image-2` を指定している。会話にツールの一覧がある場合は Discord の `/tool` で `image_generate` を追加できる。

## タスク

`task_create`、`task_list`、`task_get`、`task_cancel` は常にレジストリに登録される。
まなみの会話はツールの一覧がなければ、レジストリの全ツールを使える。新しいチャンネルにも一覧を設けない。
既存の会話に一覧がある場合はそのまま維持し、Discord の `/tool` で変更できる。
ファイル操作と `bash` も使える。`bash` は既存の sandbox 設定に従う。
サブエージェントは依頼時のモデルと effort を使い、タスクごとの作業ディレクトリで動き、結果を依頼元のチャンネルへ送る。
タスクの作業ディレクトリは、まなみの作業ディレクトリ（`~/.local/share/udamanami/work`）の中の `tasks/<id>/`。まなみのファイルツールは自分の作業ディレクトリの外を読めないので、タスクのディレクトリを外（`~/.local/share/udamanami/tasks/<id>`）に置くと、タスクが作ったファイルがまなみから見えなくなる。そのため中に置き、まなみは `tasks/<id>/...` として読める。
旧配置の `~/.local/share/udamanami/tasks/<id>` は、起動のときに `work/tasks/<id>` へ移す（移す先に同じ番号があれば触らない）。
全員に使わせる skill は、タスクが `~/.local/share/udamanami/skills/<name>/SKILL.md` に絶対パスで書く（タスクのファイルツールが作業ディレクトリの外に書けるのはここだけ）。作業ディレクトリの下の `skills/<name>/` に書いても、誰にも読み込まれない。
実行中に再起動したタスクは失敗として記録される。

タスクの `cargo` ツールは `args` に `cargo` を除く引数の配列を渡す。例えば `{"args":["test"],"cwd":"manami"}` のように使う。`cwd` は作業ディレクトリ内の相対パスで、省略すると作業ディレクトリになる。`timeout` は任意の秒数で、省略すると時間制限はない。
ネットワークを使える使い捨てコンテナで実行し、通常の `bash` の sandbox は変更しない。Rust の公式イメージ `docker.io/library/rust:1-trixie` を使い、レジストリ、Git の依存、ビルド成果物はそれぞれ Podman ボリューム `manami-agent-cargo-registry`、`manami-agent-cargo-git`、`manami-agent-cargo-target` に保存する。成果物は作業ディレクトリごとに分ける。コンテナには GitHub トークンやホストの Cargo 設定を渡さないため、認証が必要な依存は取得できない。

## GitHub CLI

`gh` ツールは `args` に `gh` または `git` から始まる引数の配列を渡して実行する。任意の `cwd` は作業ディレクトリ内の相対パス、`timeout` は秒単位で既定 120 秒、最大 600 秒。シェルを通さず、ネットワークを使える使い捨てコンテナで動く。`gh auth` と `gh config` は使えない。

GitHub で Fine-grained personal access token を作り、対象リポジトリを限定し、Repository permissions の Contents と Pull requests を Read and write にする。udasaba の実行ユーザーの `~/.config/manami/gh-token` にトークンを1行で保存し、権限を `chmod 600 ~/.config/manami/gh-token` で設定する。トークンは実行のたびに読み込まれる。

コンテナイメージは配置時に存在しなければビルドされる。手動ではリポジトリのルートから `podman build -t localhost/manami-gh:latest infra/udasaba/gh-sandbox` でビルドできる。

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
| `/model` | `luna`（`openai-codex/gpt-5.6-luna`）、`terra`（`openai-codex/gpt-5.6-terra`）、`hydrogen`（`antigravity-cli/gemini-4-hydrogen`）、`neon`（`antigravity-cli/gemini-4-neon`）、`helium`（`antigravity-cli/gemini-helium`） |
| `/effort` | いまのモデルが受け付ける値（router のカタログどおり。Codex は `off`、`low`、`medium`、`high`、`xhigh`、`max`、Antigravity は `low` から `xhigh` まで） |

- 変更は `config.json` の `model` と `effort` だけを書き換えて保存し、再起動なしで次のターンから効く。再起動しても残る。
- Discord が出す `/effort` の選択肢は起動のときに固定されるので、4つのモデルが受け付ける値をすべて並べる。いまのモデルが受け付けない値は、実行のときに断って、選べる値を答える。
- `/model` でモデルを変えたとき、いまの effort が新しいモデルで無効なら、新しいモデルの既定に戻す（カタログの既定があればそれ、なければ `medium`）。
- その provider のログインがまだのモデルは選べない。断って、実行する `manami login codex` か `manami login antigravity-cli` を答える。ログインしたあとはサービスを再起動する。
- `config.json` の `model` を、ログインしていない provider のまま起動すると、そのモデルのターンは失敗する（起動のログに `manami login` の案内が出る）。

ログインは画面のない ssh 先でも通る。URL が標準出力に出るので、手元のブラウザで開き、戻ってきた値を端末に貼る。
どれも、終わったらサービスを再起動する（`systemctl --user restart manami`）。動いているサービスは `auth.json` を起動のときにしか読まない。

### 計算と遊びのコマンド（`/calc` ほか）

旧まなみのスラッシュコマンドを、同じ名前で再実装している。`!` コマンド（`!calc` など）と同じ処理で、変数も共有する。

| コマンド | 引数 |
| --- | --- |
| `/calc` | `expr`（数式） |
| `/var` | `name`（変数名）、`expr`（式）。`_` は保存しない |
| `/varbulk` | `definitions`（`name=expr` を `;` で区切る。コードブロックも可） |
| `/deletevar` | `names`（空白区切りで複数） |
| `/listvar` | なし |
| `/dice` | `literal`（`2d6 <= 9`）、または `num`、`dice`、`operator`、`operand` |
| `/isprime` | `n` |
| `/bf` | `code`、`input` |
| `/ping`、`/help` | なし |
| `/calcsay` | `expr`（数式）。結果を代筆先に送る |
| `/channel` | `channel`（代筆先のチャンネル）。DM の代筆と `/calcsay` の送り先 |
| `/cclemon` | `opponent`（対戦相手）。サーバーのチャンネルで、ボタンの2人対戦 |

| `/imakita` | `minutes`（何分前から。既定 60） |

- `/imakita` は `src/commands/history.rs`。旧まなみは全チャンネルの発言を自前の DB に持っていたが、これは持たず、Discord から過去メッセージを読む（ioti-discord の `HostCall::rest`）。`/imakita` は直近の発言を目次つきに要約して答える。
- 要約のモデルは、チャンネルの会話の `smol` ロール（なければ本体のモデル）を、使える最低の effort で呼ぶ。答えは Discord の2000文字に切る。
- 変数は全ユーザー共有で、ホストの DB（`harness.db` の設定 `manami_vars`）に、値と作成者の表示名を保存する。旧 D1 のデータの移行はしていない。
- DM の代筆は、DM が `!` で始まらなければ代筆先（`/channel` か `!channel`、なければ `config.json` の `default_channel`）に転送する。ioti-core の入力フック（`platform::InputHook`）で足りるので、ioti-discord への追加は要らない。
- `/cclemon` は旧 `!cclemon` と同じ規則。毎ターンの技はボタンで選び、押した本人にだけ答える。15 秒で決まらなければ、選んだ側の勝ち（どちらも選ばなければ引き分け）で、ボタンを外す。旧の embed は文字にし、ボタンのメッセージは消さずにボタンだけ外す。対戦はメモリ上にあり、再起動すると続けられない。
- ioti-discord のホストコマンドは文字列の引数だけなので、旧コマンドが Discord に任せていた整数の検証（`/dice` と `/isprime` の範囲）はコマンド側でする。

### 収監、反応、文脈のコマンド（`/jail` ほか）

| コマンド | 引数 |
| --- | --- |
| `/jail` | `user`、`term`（刑期の秒数。0 から 3600、既定 15） |
| `/unjail` | `user` |
| `/allowreply` | `rate`（反応確率 0 から 100。なければ反応の許可を切り替える） |
| `/clear` | なし |

- `/jail` は環境変数 `JAIL_MARK_ROLE_ID` と `JAIL_MAIN_ROLE_ID` の2つのロールを付け、刑期のあとに外して、実行したチャンネルに知らせる。2つのどちらかが未設定なら何もしない。
- 収監の刑期（どの `/jail` の解放が有効か）はホストの DB（設定 `manami_jail`）に持つ。誰が収監中かはロールで決まる。旧と同じく起動のたびに、接続が済んだところで、ボットの `guilds`（`discord` 設定）の各サーバーでどちらかのロールを持つ全員を `Rest::members` で列挙して外し、`debug_channel` に知らせる。このとき表は空にする。手でロールを付けた人も恩赦と `/unjail` で外れる。`/unjail` もメンバーを列挙して調べる。
- 列挙には開発者ポータルで Server Members Intent を有効にする必要がある。無効だと `/unjail` は「Server Members Intent が有効か確認してね」と答え、起動時の恩赦はそのサーバーを飛ばして `debug_channel` に知らせる。起動は止まらない。
- `/allowreply` はチャンネルの `mode` と `reply_rate`（ioti-discord の `set_channel`）を書き換える。割合ありは `listen` でその確率、なしは `listen` と `mention` の切り替え（割合はそのまま）。設定のないチャンネルは `default_mode` に従う（旧は debug チャンネルだけ反応した）。
- `/clear` はそのチャンネルのスレッドで新しいエポックを始め、それ以前の発言を文脈から外す。`!clear` とその別名は作っていない。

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
