# udamanami 現行機能の棚卸しと ioti-core への仕分け案

udamanami を ioti-core の上のホストとして作り直すために、現行の機能をすべて洗い出し、移し先を仕分ける。
調査時点の udamanami は `agent` ブランチの 9703863、ioti-core は `~/programs/ioti-core` の `core/src` と `router/src` を読んだ。
コードは変更していない。件数など実データでしか分からないものは「未確認」と書き、最後の未決事項に回した。

## 0. 読み方

### 仕分けの記号

| 記号 | 意味 |
| --- | --- |
| (a) tool | ioti-core のツールとして載せる。LLM が呼ぶ。 |
| (b) host | Discord ホスト側に残す。スラッシュコマンド、イベント処理、常駐タスクなど。 |
| (c) 置換 | ioti-core の既存機構に置き換わるので、現行コードは捨てる。 |
| (d) 廃止 | 機能ごと捨てる。 |

複数にまたがるものは「主 + 従」で書く。たとえば「(b) + (a)」は、ホストのコマンドとして残しつつツールとしても出す、の意味。

### 移行の難しさ

| 段階 | 目安 |
| --- | --- |
| 低 | ほぼそのまま移せる。ioti-core 側の変更も要らない。 |
| 中 | ホスト側で新しく書く部分がある。ioti-core の公開 API だけで足りる。 |
| 高 | ioti-core 側の変更（拡張点の追加）か、設計の決め直しが要る。 |

## 1. ioti-core 側の事実

仕分けの根拠になる事実を先にまとめる。出典は `~/programs/ioti-core/core/src` 以下のファイル。

### 1.1 構造

- ioti-core は `core_lib` というライブラリで、`Core::open` が `harness.db`（SQLite、rusqlite の bundled）を開く（`lib.rs`）。Tauri アプリ（別リポジトリ）が主な利用者で、ホストが自前の `Core` を持つ前提の作りになっている。
- Bot は永続スレッドを 1 本だけ持ち、1 本のキューでターンを順に処理する（`bots.rs` 冒頭）。ユーザーの発言は走っているターンを中断して次のターンになる。
- 外部から Bot に入力する口は `bots::send_user_input`（`bots.rs`）で、出力は `CoreEvent`（`events.rs`）の購読で受ける。
- ターンの最終テキストを Discord に送る処理は `discord::turn_ended` が `bots.rs` から直接呼ばれており（`bots.rs` 1305 行付近）、出力先を差し替える口（trait や callback）は無い。

### 1.2 Discord 接続（`discord/mod.rs`）

- twilight で接続する。許可されたユーザー（`allowed_users`）の DM か、サーバーでのメンション付き発言だけを受ける。それ以外は無視する。
- 応答先は「ユーザーが最後に書いたチャンネル」1 つ。チャンネルごとの文脈は持たない。
- ネイティブのスラッシュコマンド（interaction）は扱わない。メッセージ先頭の `/compact` のようなテキストを解釈するだけ（`slash.rs`）。
- 最終テキストが空なら何も送らない（`turn_ended`）。つまり「黙る」ことは表現できる。
- トークンは `AuthStore` の `discord-bot-<bot id>` に入れたときだけ接続する。入れなければ接続しない。udamanami のトークンを ioti-core の接続機構に渡さなければ、同じトークンでゲートウェイが二重接続する事故は起きない。

### 1.3 仕分けに効く機構

| ioti-core の機構 | 要点 | 出典 |
| --- | --- | --- |
| 永続メモリ | bot 単位のスコープ。SQLite の FTS5 trigram と bm25 による全文検索。埋め込みベクトルは無い。可視性は pinned、indexed、search の 3 段階。 | `memory.rs`、`schema/00_core.sql` |
| メモリのツール | `memory_search`、`memory_get`、`memory_add`、`memory_update`、`memory_remove`。 | `tools/memory.rs` |
| 自動想起 | ユーザー発言ごとに記憶を検索し、近いものの題名を注記としてスレッドに足す。 | `recall.rs` |
| 記憶の整理 | 圧縮の直後と、アイドル 1 時間後に、LLM が記憶を統合、降格、期限切れにする。 | `consolidate.rs`、`invalidate.rs` |
| 圧縮 | 文脈が閾値を超えると要約して次のエポックに移る。 | `compaction.rs` |
| ペルソナ | `bots/<id>/SOUL.md` を凍結プレフィックスに入れ、さらに毎リクエストの末尾にリマインダとして再掲する。 | `persona.rs`（`render_soul_reminder`） |
| ユーザー情報 | `USER.md` 1 枚。全 bot 共通で、単一の利用者を前提にする。 | `persona.rs` |
| モデルの役割 | bot ごとに default、slow、smol、image、judge の役割とそれぞれのモデルと effort。 | `roles.rs` |
| 型つき判定 | 状態と質問を渡すと、選択式や点数の答えを 1 回の呼び出しで返す。judge 役を使う。 | `judge.rs` |
| 組み込みツール | read、write、edit、bash、grep、glob、web_search、web_fetch、image_generate。`Bot.tools` で絞れる。 | `tools/mod.rs` |
| ツールの追加 | `bot_tools` は固定リスト（`bots.rs` 892 行付近）。外から足せるのは MCP サーバー（`mcp_config.rs`、HTTP か stdio、bot ごとに指定）だけ。`agent::Tool` は pub なので、ioti-core 側に拡張点を作れば Rust の直接実装も可能。 | `bots.rs`、`mcp_config.rs`、`agent.rs` |
| 定期実行 | cron の routine。bot に prompt を投げ、結果を通知する。 | `routines.rs` |
| スキル | `SKILL.md` の発見、読み書き、レビュー。 | `skills.rs` ほか |
| 通知と報告 | OS 通知と Discord webhook。ユーザーが答える事項は report カードと回答フォーム。 | `notify.rs`、`reports.rs`、`forms.rs` |
| 使用量 | リクエストごとの統計、予算、サブスク上限の待機。 | `stats.rs`、`limits.rs` |
| LLM 接続 | `router` が多数のプロバイダに対応。API キーは環境変数（例 `OPENAI_API_KEY`）にも読み替えられるので、ヘッドレスでも使える。OpenAI の `gpt-5.4-mini`、`gpt-5.4-nano`、`gpt-5.6-luna` はカタログに入っている。 | `router/src/auth/env.rs`、`router/catalog.json` |
| タスクとプロジェクト | サブエージェント、worktree、プロジェクト。コーディング用で、udamanami の機能には対応が無い。 | `tasks.rs`、`projects.rs`、`worktree.rs` |
| 追記だけの注記 | `thread::append_note` はターンを起こさずスレッドに文脈を足せる。 | `thread.rs` |

### 1.4 構造上のずれ

ioti-core は「1 人の利用者が 1 体の bot と 1 本の会話をする」前提で作られている。
udamanami は「サーバー全体で多数の人が、複数チャンネルで、まなみと話す」bot である。
ここが最大のずれで、個別の機能の仕分けより先に決める必要がある（未決事項 Q1）。
具体的には次の 5 点がずれる。

1. 会話がチャンネルごとに分かれている（現行は `HashMap<channel_id, VecDeque>`）が、ioti-core は bot ごとに 1 スレッド。
2. 話しかけられていない発言にも確率で反応する。ioti-core の入力は「許可ユーザーの DM かメンション」だけ。
3. 出力先を呼び出し側が選べない（1.1）。
4. 相手が人ごとに違う。プロフィール（呼び名、好き嫌い）は人別。ioti-core の `USER.md` は 1 枚。
5. メモリは bot 単位。同じ記憶を共有する複数チャンネルの扱いは、設計次第（bot をチャンネルごとに分けると記憶が割れる）。

## 2. 全体方針案

土台は次の形を推す。

- ホストは Rust のプロセスで、`core_lib` をライブラリとしてリンクし、`Core` を 1 つ持つ。Discord への接続はホストが持ち続ける（serenity のままでよい）。ioti-core の `discord::start` は呼ばず、トークンも `AuthStore` に入れない。
- まなみは ioti-core の Bot 1 体として作る。人格は SOUL.md、記憶は ioti-core のメモリ、モデル選択は役割（roles）で行う。
- ホストは、受けた発言を `send_user_input` で Bot に入れ、`CoreEvent` から最終テキストを取って Discord に送る。
- 現行の Cloudflare Workers、D1、Vectorize は廃止し、ホストが持つ SQLite（`harness.db` の隣の別ファイル）に寄せる。
- 現行の GCE への配置は続ける。ただしコンテナの中身がホストになり、Secret Manager と SQLite のファイルだけが状態になる。

複数チャンネルの扱い、ioti-core への拡張点の追加は、ioti-core を変更する作業になる。
今回は読むだけなので、未決事項に切り出した。

## 3. 機能別の仕分け

### 3.1 Discord ホストの骨格（`app/src/main.rs`、`app/src/lib.rs`、`app/src/commands/mod.rs`）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| H1 | serenity によるゲートウェイ接続。intent は GUILD_MESSAGES、MESSAGE_CONTENT、DIRECT_MESSAGES。 | (b) | ioti-core の接続は許可ユーザーとメンションに限られ、ギルド全体の発言（MESSAGE_CONTENT）を受けられない（1.2）。ホストが接続を持つ。serenity のまま移すのがいちばん安い。ioti-core に合わせて twilight に載せ替える案もあるが、現行のコマンド実装（ボタン、collector）の書き直しが増えるので推さない。 | 低 |
| H2 | `ready` での起動処理。コミット情報のアクティビティ表示、起動あいさつ（18 種からランダム）を DEBUG_ROOM_ID に送る。 | (b) | Discord 固有の処理でありペルソナの一部でもある。あいさつ文はホストの定数、または SOUL.md 側に寄せてよい。 | 低 |
| H3 | スラッシュコマンドの登録（ギルド限定とグローバルの 2 種）と、`interaction_create` の defer と edit_response、空応答の代替文言。 | (b) | ioti-core の `slash.rs` はテキスト先頭の `/compact` などで、Discord のネイティブ interaction とは別物。ホストに残す。登録の仕組み（`ManamiSlashCommand` の配列）は整理しつつ流用する。 | 低 |
| H4 | `!` で始まる prefix コマンド、DM と ギルドの振り分け、「まなみ」呼びかけの正規表現、未知の `!` はダイスにフォールバック。 | (b) | 名指しの検出と `!dice` は Discord ホストの入力解釈。呼びかけの検出は引き続きホストでやり、ioti-core の Bot には「名指しされた」という事実を入力に添えて渡す。 | 低 |
| H5 | `has_privilege`（bot でなく、対象ギルドのメンバーであること）。 | (b) | ioti-core の `allowed_users` は個人の許可リストで、ギルド所属による許可とは違う。ホストで判定する。 | 低 |
| H6 | `DISABLED_COMMANDS` による個別無効化。 | (b) | 環境変数のままホストに残す。無くしてもよいが、運用で使うことがあるので残す。 | 低 |
| H7 | 2000 文字での分割送信（`split_for_discord`）。タイピング表示（`Typing::start`）。 | (b) | ioti-core にも同じ機能（`discord/split.rs` と typing）があるが、ホストの接続を使うので持てない。現行の関数を移す。ioti-core の側に拡張点ができれば置換できる。 | 低 |
| H8 | `message_update` と `message_delete` の D1 への反映。 | (b) | ログ保存をホストで続けるなら残る。ログの扱いは Q4。 | 低 |
| H9 | DM での代筆（`!` で始まらない DM を `room_pointer` のチャンネルへ転送）。`/channel` で送信先を設定。`/calcsay` が同じ送信先に結果を送る。 | (b) | まなみの代筆は Discord 固有の機能で、LLM とは関係が無い。`user.room_pointer` を保存し続ける。 | 低 |

### 3.2 雑談（`app/src/ai/`、`app/src/lib.rs` の `say_free_reply` ほか）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| C1 | チャンネルごとの会話バッファ（10 件、同一話者の 3 分以内の連投をマージ）と、LLM 送信時に `[時刻] 名前: 本文` を付ける整形。 | (c) + (b) | 文脈の保持は ioti-core のスレッド（イベントログと圧縮）が担う。ただしチャンネル分割は ioti-core に無い（1.4）。ホストは発言に話者名と時刻とチャンネル名を付けて渡す整形だけを持つ。方式は Q1。 | 高 |
| C2 | 第 1 段 planner。会話ログとツールから `ResponsePlan`（should_reply、points、keep_verbatim、tone など）を JSON Schema で出す。失敗時はフォールバック方針。 | (c) | ioti-core のターンが「ツールを使って考え、答える」までを 1 回で行う。points や unknowns の役割は、SOUL.md に「方針に無い事実を足さない」「分からないことは分からないと言う」と書くことで置き換える。planner が失敗したときのフォールバックは不要になる。 | 中 |
| C3 | 第 2 段 performer。`MANAMI_PROMPT` で方針をまなみの口調に写す。履歴は直近 4 件。先頭の時刻と名前の接頭辞を剥がす（`strip_leading_prefix`）。 | (c) + (b) | 口調と禁止事項は `MANAMI_PROMPT` をほぼそのまま SOUL.md に移す。ioti-core は SOUL.md を毎リクエストの末尾にも再掲するので（`render_soul_reminder`）、長い会話で口調が崩れる問題にも合う。接頭辞の剥がしは、モデルが履歴を真似て時刻を付ける問題への対処なので、ホスト側の出力整形として残す。 | 中 |
| C4 | 2 段化そのものの是非。 | (c) を推奨、代替は (b) | 推奨は 1 ターン化。理由は、planner と performer を別々に呼ぶ構成は ioti-core のスレッド、キャッシュ、統計の外で LLM を直接呼ぶことになり、土台に載せる意味が薄れるため。代替は、2 段をホストに残して `core.llm` を直接使う案。直近の改修で入れたばかりの設計なので、品質が落ちるなら戻せるよう、評価の基準を先に決めたい。Q2。 | 中 |
| C5 | 自発反応。話しかけられていない発言に、チャンネルごとの許可と確率（既定 30%）で返す。debug チャンネルは既定で許可。 | (b) + (c) | 確率による足切り（サイコロ）はホストに残す。「入るべきか」の判断は、現行では planner の `should_reply` が担っている。ioti-core では judge（`judge::ask`）で「返すか」の 2 択を判定する形に置き換えられる。黙る場合は最終テキストを空にすれば何も送られない。 | 中 |
| C6 | `/allowreply [rate]` とチャンネル設定（`reply_enabled`、`reply_rate`）。 | (b) | ホストの設定そのもの。D1 の `channel` 列をホストの SQLite に移す。 | 低 |
| C7 | `/clear` と `!clear`、`!クリア` 系の別名。チャンネルの会話バッファを消す。 | (b)、または (c) | 現行は「このチャンネルのバッファを消す」。ioti-core の等価物は `/compact`（圧縮してエポックを切る）で、消すのとは違う。Q1 の方式で意味が変わる。チャンネルごとのスレッドなら「スレッドを切り替える」、全体で 1 スレッドなら「ホスト側の注記を無視する」くらいしか無いので、`/clear` の仕様は Q1 のあとに決める。 | 中 |
| C8 | `/model <stage> [model]`、`/effort <stage> [effort]`。planner と performer の別にモデルと reasoning effort を切り替える。 | (b) | 1 ターン化すると stage が無くなるので、`/model` は Bot の default 役割のモデル、`/effort` は default 役割の effort を書き換える薄いコマンドにする（`bots::update`、`roles.rs`）。選択肢は `LLM_MODELS` の代わりに、ホストの設定で許可するモデル名の一覧にする。performer を小モデルで回していた運用は、smol 役割に寄せる案があるが、smol は ioti-core では要約や判定に使われるので別物。 | 中 |
| C9 | 推論と ツール使用の痕跡表示（`decorate_output`、`> -# ` 付きの小さな引用、`compose`）。 | (b) | 現行は第 1 段の reasoning とツール呼び出しを Discord の発言に付けている。`CoreEvent::Stream` からツール呼び出しは取れる。表示をやめるのも選択肢。ユーザーの好みなので、挙動を変えずに移す前提で (b) とする。 | 中 |
| C10 | 返信の失敗時の文言（`Error sending message: ...`）、空の会話での「やっほー！　どうしたの？」。 | (b) | ホストの定型処理。 | 低 |
| C11 | 応答の監査ログ（`manami::plan` ターゲットの tracing、`should_reply`、`plan` の JSON）。`docs/003_observability.md` に運用手順がある。 | (c) | ioti-core はターンごとのリクエストと tool_calls を `harness.db` の `requests`、`tool_calls` に残す（`schema/30_stats.sql`）。過去に遡れるので、docker logs より強い。`should_reply` の判定はホストで tracing に残す。運用ドキュメントの更新が要る。 | 低 |

#### 3.2.1 AI ツール（`app/src/ai/tools/`）

| ID | ツール | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| T1 | `watch`（現在時刻を返す） | (a) または (d) | 時刻はホストが毎ターンの入力に付けるのが筋（現行も発言に `[時刻]` を付けている）。ioti-core に現在時刻のツールは見当たらない（`bash` の `date` は使えるが、公開 bot では bash を無効にしたい）。入力に現在時刻を付けて、ツールは廃止する案を推す。 | 低 |
| T2 | `web_search_wikipedia`、`web_fetch_wikipedia` | (c) | ioti-core の `web_search`、`web_fetch` が上位互換（検索チェーンと HTML のテキスト化、`tools/web_search.rs`、`tools/web_fetch.rs`）。Wikipedia に限定したい場合は、SOUL.md に書くか `site:wikipedia.org` を使わせる。 | 低 |
| T3 | `remember`、`recall`、`amend`、`read_memory` | (c) | ioti-core の `memory_add`、`memory_search`、`memory_update`、`memory_get` に 1 対 1 で対応する。さらに自動想起（`recall.rs`）が付く。違いは検索方式（意味検索から全文検索へ）で、これは機能の後退。Q3。 | 中 |
| T4 | `remember_profile`（相手の呼び名、好きな話題、嫌いな話題を人別に保存） | (a) または (c) | ioti-core に人別のプロフィールは無い（`USER.md` は 1 枚）。選択肢は 2 つ。(1) ホストが人別プロフィールを SQLite に持ち、ターンの入力に差し込み、更新用のツールを (a) として足す（現行どおり）。(2) プロフィールもメモリに `title` 付きで保存し、`memory_search` で引く。(1) は現行の動作を保つが ioti-core に拡張点が要る（Q5）。(2) は追加実装が要らず、ツールも増えない。推奨は (2) を起点にし、使い勝手が足りなければ (1)。 | 中 |

### 3.3 要約と記憶（`app/src/summarizer.rs`、`app/src/commands/summarize.rs`、`imakita.rs`、`memory.rs`）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| S1 | 自動要約の常駐タスク。5 分ごとに候補を引き、6 時間無言か未要約が 100 件たまったチャンネルを要約して memory に保存。人間の発言が 1 件以上、100 文字以上のときだけ。`MEMORY_SUMMARY_PROMPT` は「伝聞の形で書く」「夢日記を事実にしない」と決めている。 | (c) | ioti-core の圧縮（`compaction.rs`）が要約を作り、整理（`consolidate.rs`）が記憶に取り込む。ただし対象が違う。現行は「チャンネルごとの会話セッションをひと区切りごとに、出所（チャンネル名と日時）付きの記憶にする」。ioti-core は「1 本のスレッドを閾値で圧縮する」。チャンネルの出所を残す要件が大事なら、`MEMORY_SUMMARY_PROMPT` を使う小さなホストタスク (b) を残す案が堅い。そのタスクは `memory::add` で記憶を足せばよい。 | 高 |
| S2 | `/summarize`（今のチャンネルの未要約分をただちに記憶化）。 | (b) | S1 と同じ扱い。S1 を (c) にするなら (d)。S1 を (b) で残すなら同じ関数を呼ぶ。 | 中 |
| S3 | `/imakita [minutes]`、`!imakita`、`!今北産業`。直近 N 分（既定 60）のログを `MATOME_PROMPT` で目次つきに要約。 | (b) | チャンネルのログを時間で引いて 1 回だけ LLM に投げる単発の処理で、会話の一部ではない。ホストのコマンドとして残し、LLM 呼び出しは `core.llm` を直接使う（smol 役割のモデルが合う）。ログはホストの SQLite（Q4）から引く。 | 中 |
| S4 | `/memory list|get|search`（まなみの記憶を覗く。ページ送り）。 | (b) | `memory::list`、`memory::get`、`memory::search` を呼んで整形するだけの薄いコマンドにできる。ioti-core の UI（Tauri アプリ）はこのホストには無いので、閲覧手段は Discord か別の画面が要る。コマンドを残す。 | 低 |
| S5 | workers の memory ページ（一覧、本文の連結、検索）。 | (c) | 現行は D1 の `memory` と `memory_chunk` を chunk 順に連結して返す HTTP API（`workers/src/memory.rs` の `list_memories`、`get_memory`）。専用の Web UI は無い（workers に HTML は無く、`ui` に当たるものは存在しない）。閲覧は S4 のコマンドで足りる。 | 低 |
| S6 | Vectorize による意味検索（チャンク分割、`text-embedding-3-small`、近傍検索）。 | (c) だが後退あり | ioti-core は埋め込みを持たない。全文検索（trigram と bm25）と自動想起で置き換える。日本語の言い換えや表記ゆれに弱くなる可能性がある。Q3。 | 高 |

### 3.4 計算機とコマンド（`app/src/calculator.rs`、`parser.rs`、`app/src/commands/*.rs`、`app/src/cclemon.rs`）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| K1 | `calculator.rs`（約 3000 行。式のパーサ、ラムダ、リスト、オブジェクト、標準ライブラリ、遅延評価、テスト付き）。 | (b) + (a) | 純粋な計算なので、ライブラリとしてホストのリポジトリに残す。コマンド（`/calc`）は (b)。LLM にも使わせたい（現行のモデルは大きな数の計算をよく間違える）ので、ツール (a) としても出す。ツールにするには ioti-core の拡張点か MCP サーバーが要る（Q5）。MCP にするなら stdio の小さなプロセスで、ホストの中に同居させる必要は無い。 | 低（コマンド）、中（ツール） |
| K2 | `/calc`、`/calcsay`（結果を代筆先に送る）。 | (b) | K1 のとおり。 | 低 |
| K3 | `/var`、`/varbulk`、`/deletevar`、`/listvar`。変数を D1 の `calc_var` に保存し、起動時に全件を読み込む。変数名は全ユーザーで共有（主キーは `var_name`）。 | (b) | ホストの SQLite の `calc_var` テーブルに移す。起動時にメモリへ読み込む作りはそのまま。ioti-core に対応物は無い。 | 低 |
| K4 | `parser.rs`（nom によるダイス式のパース）と `/dice`、`!dice`、`![n]d<m>`（`dice.rs`）。未知の `!` のフォールバック先。 | (b) | 乱数と式の解釈でありペルソナとは無関係。そのまま移す。`!dice` のフォールバックは H4 に含まれる。 | 低 |
| K5 | `/isprime`。 | (b)、または (d) | 計算機で足りる機能に見えるが、実装が小さいので残す。K1 を LLM に使わせられれば不要になる。 | 低 |
| K6 | `/bf`（Brainfuck インタプリタ）。 | (b)、または (d) | 遊びの機能。実装が自己完結していて、残すコストは小さい。使われていないなら廃止してよい。Q7。 | 低 |
| K7 | `/ping`、`/help`、`!help`、`!たすけて`、`!助けて`。 | (b) | 起動確認と自己紹介。`/help` の文面は新しいコマンド一覧に合わせて書き直す。 | 低 |
| K8 | `/fetch [count]`。Discord API から古いメッセージを遡って取得し、D1 に取り込む。 | (b) | ログ保存をホストで続けるなら残る（Q4）。ログを持たない方針なら (d)。 | 中 |
| K9 | `/cclemon`、`!cclemon <相手>`。2 人対戦のゲーム。ボタンと collector（15 秒のタイムアウト）を使う。 | (b) | Discord の対話 UI で、ioti-core とは関係が無い。serenity のまま移せる。 | 低 |
| K10 | `/jail <user> [term]`、`/unjail <user>`、起動時の全員恩赦。ロール 2 つ（`JAIL_MARK_ROLE_ID`、`JAIL_MAIN_ROLE_ID`）を付け外しし、刑期後に自動で外す。収監状況は `DashMap` でメモリだけに持つ。 | (b) | Discord のロール操作で、ioti-core とは関係が無い。再起動時に全員を恩赦する作りなので、永続化の問題も無い。 | 低 |

### 3.5 Cloudflare Workers と共有型（`workers/`、`shared/`）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| W1 | Worker 本体（Bearer 認証、ルーティング、`/message`、`/user`、`/channel`、`/calcvar`、`/memory`）。 | (c) | ホストが SQLite を直接開けば、HTTP の層と認証が丸ごと要らなくなる。Cloudflare のデプロイ（wrangler、worker-build、D1 マイグレーション）が消える。 | 中 |
| W2 | D1 のテーブルとマイグレーション 4 本。`channel`、`user`、`message`、`calc_var`、`memory`、`memory_chunk`。 | (b) と (c) に分割 | `channel`、`user`、`message`、`calc_var` はホストの SQLite に同じスキーマで移す。D1 は SQLite なので、スキーマとデータをそのまま持ち込める。`memory`、`memory_chunk` は ioti-core のメモリに変換して入れる（データ移行 DT2 を参照）。 | 中 |
| W3 | メッセージのログ API（`/message` の POST、PUT、DELETE、GET と JOIN によるユーザー名の付与）。 | (b) | Q4 で決める。ログをホストの SQLite に持つ場合は、`rusqlite` で書き直す。`db/workers_api.rs`（312 行）と `db/mod.rs`（475 行）が `rusqlite` の呼び出しに置き換わる。 | 中 |
| W4 | 自動要約の候補抽出（`/channel/summary/candidates`、`/channel/summary`）。 | S1 に従う | S1 を残すなら SQL に直す。 | 中 |
| W5 | `shared` クレート（bot と worker の DTO、`UserProfile::to_prompt`）。 | (d) | Worker が無くなると、共有する相手がいない。必要な型はホストのクレート内に移す。`to_prompt`（プロフィールをプロンプトの形に整形）は T4 の方式に従う。 | 低 |
| W6 | 埋め込み生成（OpenAI `text-embedding-3-small`）と Worker 側の `OPENAI_API_KEY`。 | (d) | S6 のとおり、ioti-core は埋め込みを使わない。Worker の secret もこれで不要になる。 | 低 |

### 3.6 インフラとデプロイ（`infra/`、`app/deploy/`、`app/Dockerfile`、`.github/workflows/`）

| ID | 現行の機能 | 仕分け | 推奨と理由 | 難しさ |
| --- | --- | --- | --- | --- |
| I1 | `infra/`（Terraform）。API の有効化、Artifact Registry、実行用サービスアカウント、Secret Manager の箱、Workload Identity Federation、CI 用サービスアカウント。 | (b) 流用 | GCE で動かし続けるなら、そのまま使える。Cloudflare 関連は元々管理対象外なので、変更は不要。 | 低 |
| I2 | `app/Dockerfile`（cargo-chef）、`app/entrypoint.sh`（Secret Manager から環境変数を読んで起動）。 | (b) 流用 | ホストのバイナリを入れ替えるだけでよい。ただし ioti-core は `edition = "2024"` と rusqlite の bundled（C コンパイラが要る）に依存するので、ビルドイメージの Rust のバージョンと apt のパッケージを確認する。`DATABASE_PATH=/data/db.sqlite` の既定値は、ホストでも `harness.db` と同じディレクトリで流用できる。 | 低 |
| I3 | `app/deploy/cloud-init.yaml`（COS の起動構成、systemd でコンテナを起動）と、`udamanami.env.example`。 | (b) 流用 | ボリュームのマウント先（`/var/lib/udamanami` を `/data` に）をそのまま使い、`harness.db` と SQLite を同じ場所に置く。env の例は新しい変数一覧（4.1）に合わせて書き直す。 | 低 |
| I4 | `.github/workflows/deploy.yml` の `deploy-workers` ジョブ（D1 マイグレーションと Worker のデプロイ）。 | (d) | W1 が消えるので不要。 | 低 |
| I5 | `deploy.yml` の `deploy` ジョブ（イメージのビルドと push、user-data の書き換えと VM の reset）。 | (b) 流用 | そのまま使う。reset で VM が再起動するので、実行中のターンは落ちる。ioti-core は journal から再開する作りなので（`limits.rs` の記述）、影響は小さい見込みだが、未確認。 | 低 |
| I6 | `ci.yml`（nightly の clippy、`-D warnings`）。 | (b) 流用 | 新しいホストでも clippy は回す。ioti-core を path 依存か git 依存にするので、CI で ioti-core をどう取るかを決める必要がある（Q8）。 | 中 |
| I7 | `pr_notification.yml`（PR を Discord に通知）。 | (b) 流用 | udamanami のコードとは独立。そのまま残す。 | 低 |
| I8 | `docs/002_deploy.md`、`docs/003_observability.md`、`README.md` の SQLite への言及。 | 書き直し | 現行のドキュメントには実態とのずれがある。README と `002_deploy.md` は「SQLite を VM に置く」と書いているが、コードは D1 を HTTP で叩いており（`app/src/db/workers_api.rs`）、SQLite を開く処理は無い（`app/Cargo.toml` に sea-orm や rusqlite は無い）。`app/generate_entity.sh` も古い。新しい構成に合わせて書き直す。 | 低 |

## 4. 環境変数

### 4.1 現行の変数の行き先

| 変数 | 現行の用途 | 行き先 | 備考 |
| --- | --- | --- | --- |
| `DISCORD_TOKEN` | Discord ボットのトークン | ホストが引き続き使う | ioti-core の `AuthStore` には入れない（1.2）。 |
| `DISCORD_GUILD_ID` | 対象ギルド | ホストが引き続き使う | |
| `DEFAULT_CHANNEL_ID` | 代筆先が未設定のときの既定の送信先 | ホストが引き続き使う | 必須のまま。 |
| `DEBUG_ROOM_ID` | AI 雑談とあいさつのチャンネル | ホストが引き続き使う | 「このチャンネルは必ず反応する」の既定にも使われる（C5）。 |
| `JAIL_MARK_ROLE_ID`、`JAIL_MAIN_ROLE_ID` | jail のロール | ホストが引き続き使う | |
| `DISABLED_COMMANDS` | コマンドの無効化 | ホストが引き続き使う | |
| `COMMIT_HASH`、`COMMIT_DATE` | バージョン表示 | ホストが引き続き使う | Dockerfile の build-arg から入る。 |
| `LLM_API_KEY`（または `OPENAI_API_KEY`） | LLM の API キー | `OPENAI_API_KEY` に読み替え | ioti-core の `router` が `OPENAI_API_KEY` を環境変数から読む（`auth/env.rs`）。`LLM_API_KEY` の別名はやめて、変数名を 1 つにする。 |
| `LLM_BASE_URL` | OpenAI 互換の base URL | 廃止の見込み | ioti-core ではプロバイダごとの接続先はカタログ側にある。OpenRouter など別プロバイダを使う場合は、そのプロバイダの名前で指定する。互換エンドポイントを自前で指す運用があれば Q6。 |
| `LLM_MODELS` | `/model` で選べる一覧 | ホストの設定として残す | 一覧はホストが持ち、モデル名は `openai/gpt-5.4-mini` のように provider 付きにする。 |
| `LLM_MODEL`、`LLM_EFFORT` | 既定のモデルと effort | Bot の default 役割に移す | 初回起動時にホストが Bot を作るか更新する。 |
| `LLM_PLANNER_MODEL`、`LLM_PLANNER_EFFORT`、`LLM_PERFORMER_MODEL`、`LLM_PERFORMER_EFFORT` | 2 段それぞれのモデルと effort | C4 が (c) なら廃止 | 2 段を残すならそのまま残す。 |
| `WORKERS_API_URL`、`WORKERS_API_TOKEN` | Worker への接続 | 廃止 | W1 のとおり。 |
| `DATABASE_PATH` | SQLite の保存先 | 実質未使用なので、ホストの `DATA_DIR` に置き換え | 現行のコードは読んでいない（I8）。 |
| `UDAMANAMI_ENV_SECRET` | Secret Manager の参照 | ホストが引き続き使う | `entrypoint.sh` が読む。 |

### 4.2 新しく要る変数

| 変数 | 用途 |
| --- | --- |
| `DATA_DIR` | `harness.db` とホストの SQLite の置き場所（ioti-core の `data_dir`）。 |
| `OPENAI_API_KEY` | LLM と画像生成。上のとおり名前を揃える。 |
| ioti-core の他の資格情報 | `web_search` のチェーンは Brave や Exa などの API キーを環境変数から読む（`auth/env.rs`）。検索を使うなら、どれを使うか決めて Secret Manager に足す。未確認。 |

### 4.3 Worker 側の secret

`OPENAI_API_KEY`（埋め込み用）と `AUTH_TOKEN` は Worker 側にのみ存在する。Worker の廃止とともに削除する。

## 5. データの移行

### 5.1 判断

| ID | データ | 現在の場所 | 移行 | 方法と理由 | 難しさ |
| --- | --- | --- | --- | --- | --- |
| DT1 | VM 上の SQLite（`/var/lib/udamanami/db.sqlite`） | GCE のブートディスク | 不要 | コードは SQLite を開いておらず（I8）、中身は D1 に移行済みの旧データと見られる（`docs/001_sketch.md` の「D1へDBを移行」、コミット ade08d4）。ただしファイルが残っているかと中身は、VM に入らないと確認できない（未確認）。VM を作り直す前に 1 回だけバックアップを取り、新しい構成が安定してから消す。 | 低 |
| DT2 | `memory`、`memory_chunk`（D1）、Vectorize のベクトル | Cloudflare | 要。ただしベクトルは捨てる | `wrangler d1 export` で取り出し、`memory_id` ごとに `memory_chunk` を `chunk_index` 順に連結して本文を復元し、`memory::add` で ioti-core のメモリに入れる。`source = 'auto_summary'` の記憶は `channel_name` と `occurred_at` を本文の先頭に書き込み（列は ioti-core に無い）、可視性は `search`（プロンプトに載せない）。手動の記憶（`remember` 由来）は `indexed`（題名だけをプロンプトに載せる）。件数と総文字数は未確認で、プロンプトの予算（`memory::budget`）を超えるなら `search` に寄せる。ベクトルは移す先が無い。 | 中 |
| DT3 | `user`（`user_id`、`username`、`room_pointer`、プロフィール 3 列） | D1 | 要 | `room_pointer` は代筆に必須なので、ホストの SQLite にそのまま移す。プロフィールは T4 の方式による。(2) なら、人ごとに 1 件の記憶に変換する。 | 低 |
| DT4 | `channel`（名前、`is_thread`、`reply_enabled`、`reply_rate`、`last_summarized_at`） | D1 | 要 | `reply_enabled` と `reply_rate` は設定なので移す。`last_summarized_at` は S1 を残す場合だけ。 | 低 |
| DT5 | `message`（ギルドの全発言ログ） | D1 | Q4 次第 | 件数は未確認。ホストで `/imakita` や自動要約、`/fetch` を続けるなら、D1 のダンプを SQLite に取り込む（スキーマは同一で、そのまま入る）。ioti-core のスレッドには取り込まない（1 本の会話に全チャンネルの過去ログを入れると文脈が壊れる）。ログを持たない方針なら移行しない。 | 低 |
| DT6 | `calc_var`（変数名、値の JSON、作成者） | D1 | 要 | ホストの SQLite に同じスキーマで移す。値は `EvalResult` の JSON で、`calculator.rs` を移せば読める。 | 低 |
| DT7 | 現行の会話バッファ（メモリ上の 10 件） | プロセスのメモリ | 不要 | 再起動で消える設計。 | 低 |
| DT8 | jail の収監状況 | プロセスのメモリ | 不要 | 起動時に全員恩赦する設計。 | 低 |

### 5.2 手順の骨子

1. `wrangler d1 export udamanami --remote` で全テーブルのダンプを取る（読み取りのみ。現行の bot は止めなくてよい）。
2. `message`、`channel`、`user`、`calc_var` を新しい SQLite にそのまま流し込む。
3. `memory` と `memory_chunk` を変換するスクリプトで、ioti-core の `memory::add` を呼ぶ小さな一回限りのバイナリを書く。
4. 切り替えの日に、現行の bot を止めて差分（ダンプ以降の発言と記憶）を取り直し、新しいホストを起動する。
5. 新しい構成が安定してから、Worker、D1、Vectorize、Artifact Registry の古いイメージを削除する。

## 6. ioti-core 側に必要になる変更（候補）

ioti-core は今回読むだけで、変更は別の作業になる。仕分けの前提になるので、候補を並べておく。

| ID | 変更 | 目的 | 関連 |
| --- | --- | --- | --- |
| X1 | ターンの出力先を差し替える口（`turn_ended` の trait 化か callback） | ホストが接続を持ったまま、最終テキストを自分で送る | H7、C1 |
| X2 | 複数の会話スレッド（Bot 1 体の下にチャンネルごとのスレッドなど）、またはスレッドごとの入力と出力 | チャンネルごとの文脈 | C1、C7、Q1 |
| X3 | ホストが `Tool` を追加できる口（`bot_tools` への注入） | 計算機とプロフィールのツール | K1、T4、Q5 |
| X4 | 入力に「話者」と「チャンネル」の属性を付ける口 | 多人数の発言の識別 | C1、T4 |

X1 だけなら小さな変更で済む。X2 は設計に関わる大きな変更になる。X2 を避ける案は Q1 に書いた。

## 7. 未決事項（ユーザーに聞くこと）

どれも、背景を知らなくても答えられるように書く。推奨を添えた。

### Q1 チャンネルごとの会話文脈の持ち方

現行のまなみは、チャンネルごとに別の会話を持っている。ioti-core の Bot は 1 体につき会話が 1 本だけ。

- 案 A: ioti-core を変更し、1 体の Bot の下にチャンネルごとの会話を持てるようにする（X2）。現行の挙動をいちばん素直に再現でき、記憶も 1 つに揃う。変更が大きい。
- 案 B: Bot を 1 体だけ作り、全チャンネルの発言を 1 本の会話に「どのチャンネルの誰の発言か」の注記つきで流す。ioti-core は変えなくてよいが、チャンネル間で文脈が混ざり、圧縮の頻度も上がる。
- 案 C: チャンネルごとに Bot を作る。ioti-core は変えなくてよいが、記憶が Bot ごとに割れる。
- 推奨は案 A。設計の筋がよく、作業量は理由にしない方針に合う。

### Q2 planner と performer の 2 段構成をやめてよいか

現行は 2 回の LLM 呼び出しで返信を作る（内容を決める段と、まなみの口調に写す段）。ioti-core の 1 回のターンに統合すると、口調の品質や「方針に無いことを言わない」性質が変わるおそれがある。

- 案 A: 1 ターンに統合し、SOUL.md で口調と禁止事項を担わせる。黙るかどうかは判定の呼び出しで決める。仕組みがいちばん単純。
- 案 B: 2 段をホストに残す。品質は現行のまま。ioti-core のスレッド、記憶、統計の外で動く部分が残る。
- 推奨は案 A で作り、同じ会話ログで現行の出力と見比べて、明らかに劣るなら案 B に戻す。

### Q3 記憶の検索を意味検索から全文検索に変えてよいか

現行は埋め込みによる意味検索で、言い換えや表記ゆれにも当たる。ioti-core は全文検索（3 文字以上の部分一致と bm25）で、自動想起もこれに基づく。

- 案 A: ioti-core の全文検索をそのまま使う。移行は単純。
- 案 B: ioti-core に埋め込み検索を足す、またはホスト側で別の索引を持つ。
- 推奨は案 A。まず使ってみて、取りこぼしが目立てば案 B を検討する。

### Q4 ギルドの発言ログをホストの SQLite に持ち続けるか

現行は全チャンネルの発言を D1 に保存し、`/imakita`、自動要約、`/fetch` が使う。

- 案 A: ホストの SQLite に持ち続ける。D1 のダンプをそのまま取り込める。
- 案 B: 持たない。`/imakita` は Discord API から直接取得し、自動要約と `/fetch` は廃止する。
- 推奨は案 A。ログが無いと過去の発言を使う機能がすべて消える。

### Q5 ホストの独自ツール（計算機、人別プロフィール）をどう載せるか

ioti-core の Bot に外部からツールを足す口は今のところ MCP だけ。

- 案 A: ioti-core に、ホストがツールを足せる口を作る（X3）。
- 案 B: 計算機を stdio の MCP サーバーとして別プロセスで動かす。ioti-core は変えなくてよい。プロフィールはメモリに保存する（T4 の案 2）。
- 推奨は案 A。ただし Q1 で ioti-core を変更するなら、同時に入れるのが自然。

### Q6 `LLM_BASE_URL`（OpenAI 互換の別エンドポイント）を使っているか

現行は OpenRouter や LiteLLM などに向けられる。ioti-core では、対応しているプロバイダの名前で指定する方式になる。互換エンドポイントを自前で指す運用があるなら、それが動くか確認が要る。使っていなければ変数ごと廃止する。

### Q7 遊び系のコマンドを残すか

`/bf`、`/isprime`、`/cclemon`、`/jail` と `/unjail`、`/dice`。実装は自己完結していて、残す費用は小さい。実際に使われているかは、この調査では分からなかった。

- 推奨は全部残す。外すなら使われていないと分かった時点で。

### Q8 CI での ioti-core の取り込み方

ioti-core は `~/programs/ioti-core` にあり、path 依存にすると CI とデプロイ用の Docker ビルドから見えない。

- 案 A: git 依存にして、CI は認証つきで取得する（ioti-core が非公開なら deploy key か token が要る）。
- 案 B: ioti-core を git の submodule にする。
- 推奨は案 A。

### Q9 まなみに持たせるツールの範囲

ioti-core の Bot は、既定では read、write、bash などのコーディング用ツールを持つ。多人数のサーバーで公開する bot にこれらを持たせるのは危険で、`Bot.tools` を `web_search`、`web_fetch`、`image_generate` などに絞る必要がある。タスク、プロジェクト、routine のツールは常に載るので（`bots.rs` の `bot_tools`）、外せない場合は、それらの扱いも決めたい。

- 推奨は `tools` を絞り、タスク系は ioti-core 側で外せるようにする（X3 と同じ拡張点で、載せるツールを選べるようにする）。

### Q10 移行の切り替え方

現行の bot を止めてから新しいホストを起動する切り替え（数分の停止）にするか、同じトークンで 2 つを並走させない前提で、まず別のテスト用 bot で動作確認をしてから切り替えるか。

- 推奨は後者。テスト用のトークンとサーバーを使い、挙動を見比べてから本番に切り替える。
