//! The slash commands that read a channel's past messages: `/imakita`, `/summarize` and `/fetch`.
//!
//! The old bot kept every message of every channel in its own database and these three read it. This one keeps no
//! log (ioti-discord hands a host only what mentions it), so they read the channel through Discord instead
//! (`HostCall::rest`, `Rest::messages`): `/imakita` and `/summarize` take what they need from there, and `/fetch`
//! writes the older messages it reads into the table `manami_log` of the Core's database.
//!
//! - `/imakita [minutes]`: the last `minutes` (default 60) of the channel, summarized once with a table of contents.
//! - `/summarize`: what the channel said since the last `/summarize` (at most the last 24 hours, the first 200
//!   messages) is made into one memory, told as hearsay (`MEMORY_SUMMARY_PROMPT`). Too little to remember moves the
//!   mark all the same. The memory is the shared one, with the channel's name in its title.
//! - `/fetch [count]`: up to `count` (default 100, at most 1000) messages older than the oldest of the channel in
//!   `manami_log`, or the latest ones when it has none.
//!
//! The model is the `smol` role of the conversation of the channel (the bot's own model without one) at the lowest
//! effort it serves, like the old `default_model` with `low`. Answers are cut to Discord's 2,000 characters.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

use futures::future::BoxFuture;
use ioti_core::agent::{self, Attribution};
use ioti_core::memory::{self, NewMemory};
use ioti_core::scopes::ScopeRef;
use ioti_core::{Core, TurnSetup, consolidate, roles, thread};
use ioti_discord::{HostCall, HostCommand, HostMessage, HostOption, OptionKind, Rest};
use ioti_router::{Content, Context, Effort, Message, SystemBlock, thinking};

/// Discord's limit on a message.
const LIMIT: usize = 2000;
const MINUTES_DEFAULT: i64 = 60;
const FETCH_DEFAULT: i64 = 100;
const FETCH_MAX: i64 = 1000;
/// Pages (of 100 messages) read back for one command; a longer stretch is cut at the oldest page read.
const MAX_PAGES: usize = 10;
/// How far back `/summarize` goes the first time in a channel.
const LOOKBACK_MS: i64 = 24 * 3600 * 1000;
/// Messages one `/summarize` takes.
const MAX_MESSAGES: usize = 200;
const MIN_HUMAN_MESSAGES: usize = 1;
const MIN_HUMAN_CHARS: usize = 100;
/// The setting that holds, by channel, the time (ms) up to which `/summarize` has remembered.
const MARK_KEY: &str = "manami_summarized";

const MATOME_PROMPT: &str = r"
## 指示
与えられたチャットログから、会話内容を正確に要約しなさい。

## 出力形式
出力は以下の形式に従いなさい。
``` Markdown
## 目次
- <トピック1>
- <トピック2>
...

## <トピック1>
<要約内容1>

## <トピック2>
<要約内容2>

...
```
";

/// A conversation session of a channel, made into a memory for later. It is not a read-and-throw-away answer like
/// `MATOME_PROMPT`'s, so it keeps who said what and that it was only said.
const MEMORY_SUMMARY_PROMPT: &str = r"
## 指示
与えられたチャットログは、あるチャンネルでひと段落した会話です。
これを「まなみ」が後日思い出すための記憶として要約しなさい。

## NOTE: 事実として断定しないこと
チャンネルによっては、そこで語られた内容は現実の出来事ではありません（夢日記、創作、ネタなど）。
末尾に示されるチャンネル名を必ず踏まえなさい。
「宇田は空を飛んだ」ではなく「宇田が空を飛んだ夢の話をしていた」のように、
必ず「誰々が〜と言っていた」「〜という話をしていた」という伝聞の形で書きなさい。
誰の発言かを必ず残しなさい。

## 残すべき情報
- 誰が何を言ったか
- そのときのそのチャンネルでの話題、トピック、およびその詳細
- 決まったこと、約束したこと、予定
- 各人の好み・事実・状況の変化
- 話題になった固有名詞（作品名・製品名・人名・地名・技術名など）は原文のまま残す
- 未解決の質問や、持ち越しになった話

## 落としてよい情報
- 挨拶・相槌などの短い反応
- コマンドの実行結果（ダイスの出目、計算結果、エラー出力などの機械的な出力）

## 出力形式
- 箇条書きの日本語。
- 前置き・後書き・見出しは書かない。要約本文のみを出力する。
- 記憶として残す価値のある内容が一つも無い場合は、`SKIP` の4文字だけを出力する。
";

/// Discord's past messages of a channel, newest first (`Rest::messages`); a fake in the tests.
trait Pager: Send + Sync {
    fn page<'a>(
        &'a self,
        channel: &'a str,
        limit: u16,
        before: Option<&'a str>,
    ) -> BoxFuture<'a, anyhow::Result<Vec<HostMessage>>>;
}

impl Pager for Rest {
    fn page<'a>(
        &'a self,
        channel: &'a str,
        limit: u16,
        before: Option<&'a str>,
    ) -> BoxFuture<'a, anyhow::Result<Vec<HostMessage>>> {
        Box::pin(self.messages(channel, limit, before))
    }
}

pub fn register(core: &Core) -> anyhow::Result<()> {
    let integer = |name: &str, description: &str, min, max| HostOption {
        name: name.into(),
        description: description.into(),
        kind: OptionKind::Integer,
        min: Some(min),
        max,
        ..Default::default()
    };
    let commands = [
        command(
            "imakita",
            "今北産業",
            vec![integer("minutes", "何分間のログを取得するか", 0, None)],
            |c| Box::pin(async move { imakita(&c.core, &c.rest, &c).await }),
        ),
        command("summarize", "直近の会話を要約して記憶する", vec![], |c| {
            Box::pin(async move { summarize(&c.core, &c.rest, &c).await })
        }),
        command(
            "fetch",
            "このチャンネルに投稿された、覚えているのより古いメッセージを取得するよ！",
            vec![integer("count", "取得するメッセージの数", 0, Some(FETCH_MAX))],
            |c| Box::pin(async move { fetch(&c.core, &c.rest, &c).await }),
        ),
    ];
    commands.into_iter().try_for_each(|c| ioti_discord::add_command(core, c))
}

fn command(
    name: &str,
    description: &str,
    options: Vec<HostOption>,
    run: impl Fn(HostCall) -> BoxFuture<'static, String> + Send + Sync + 'static,
) -> HostCommand {
    HostCommand {
        name: name.into(),
        description: description.into(),
        options,
        run: Arc::new(move |c| {
            let answer = run(c);
            Box::pin(async move { Ok(answer.await) })
        }),
    }
}

/// What a command needs of its call.
struct Where {
    thread_id: i64,
    channel: String,
    guild: Option<String>,
}

impl From<&HostCall> for Where {
    fn from(c: &HostCall) -> Self {
        Self { thread_id: c.thread_id, channel: c.channel_id.clone(), guild: c.guild_id.clone() }
    }
}

async fn imakita(core: &Core, pager: &dyn Pager, call: &HostCall) -> String {
    let minutes = call.integer("minutes");
    let setup = core.turn_setup(call.thread_id);
    let answer = make_matome(core, pager, &call.into(), setup, minutes, now_ms()).await;
    if answer.is_empty() { "うまくまとめられなかったよ".into() } else { fit(&answer) }
}

/// The summary, or empty when it failed.
async fn make_matome(
    core: &Core,
    pager: &dyn Pager,
    at: &Where,
    setup: anyhow::Result<TurnSetup>,
    minutes: Option<i64>,
    now: i64,
) -> String {
    let from = now - minutes.unwrap_or(MINUTES_DEFAULT).max(0) * 60_000;
    let log = match since(pager, &at.channel, from).await {
        Ok(log) => log,
        Err(e) => {
            tracing::warn!("imakita: fetching the log: {e:#}");
            return String::new();
        }
    };
    if log.is_empty() {
        return "まとめるログがないよ".into();
    }
    let setup = match setup {
        Ok(s) => s,
        Err(e) => {
            tracing::warn!("imakita: {e:#}");
            return String::new();
        }
    };
    ask(core, &setup, "imakita", MATOME_PROMPT, &render(&log)).await.unwrap_or_else(|e| {
        tracing::warn!("imakita: {e:#}");
        String::new()
    })
}

async fn summarize(core: &Core, pager: &dyn Pager, call: &HostCall) -> String {
    let at = Where::from(call);
    let setup = core.turn_setup(at.thread_id);
    run_summarize(core, pager, &at, setup, now_ms()).await
}

async fn run_summarize(
    core: &Core,
    pager: &dyn Pager,
    at: &Where,
    setup: anyhow::Result<TurnSetup>,
    now: i64,
) -> String {
    let mark = marks(core).get(&at.channel).copied().unwrap_or(now - LOOKBACK_MS);
    let mut log = match since(pager, &at.channel, mark).await {
        Ok(log) => log,
        Err(e) => return format!("チャンネル一覧の取得に失敗しちゃったよ…… Error: {e}"),
    };
    // `since` includes the boundary; the message at the mark was in the last session.
    log.retain(|m| m.timestamp_ms > mark);
    log.truncate(MAX_MESSAGES);
    let (Some(first), Some(last)) = (log.first(), log.last()) else {
        return "もう全部知ってるよ！".into();
    };
    let (start, end) = (first.timestamp_ms, last.timestamp_ms);

    if let Some(reason) = skip_reason(&log) {
        set_mark(core, &at.channel, end);
        return format!("記憶しなかったよ（{reason}）。ここまでは要約済みにしておくね。");
    }

    let name = channel_name(core, at);
    let system = format!("{MEMORY_SUMMARY_PROMPT}\n\n## このログのチャンネル\n#{name}");
    let summary = match setup {
        Ok(setup) => ask(core, &setup, "summarize", &system, &render(&log)).await,
        Err(e) => Err(e),
    };
    let summary = match summary {
        Ok(s) => s.trim().to_owned(),
        Err(e) => return format!("あれー、要約に失敗しちゃった…… Error: {e}"),
    };
    if summary.is_empty() || summary == "SKIP" {
        set_mark(core, &at.channel, end);
        return "記憶しなかったよ（モデルが記憶に値しないと判断した）。ここまでは要約済みにしておくね。".into();
    }

    let title = format!("#{name} の会話");
    let text = format!("（{} ごろの会話）\n{summary}", stamp(start));
    match memory::add(core, ScopeRef::ALL, &NewMemory { title: Some(title.clone()), ..NewMemory::new("indexed", &text, "summarize") }) {
        Ok(_) => {
            set_mark(core, &at.channel, end);
            fit(&format!("「{title}」を記憶したよ！"))
        }
        Err(e) => format!("あれー、要約に失敗しちゃった…… Error: {e}"),
    }
}

/// The people's messages are what is worth remembering; ours and the `!` commands are not.
fn skip_reason(log: &[HostMessage]) -> Option<&'static str> {
    let human: Vec<&HostMessage> =
        log.iter().filter(|m| !m.author_is_bot && !m.content.starts_with('!')).collect();
    if human.len() < MIN_HUMAN_MESSAGES {
        return Some("人間の発言が少なすぎる");
    }
    if human.iter().map(|m| m.content.chars().count()).sum::<usize>() < MIN_HUMAN_CHARS {
        return Some("人間の発言が短すぎる");
    }
    None
}

/// The channel's name as its conversation knows it, else its id.
fn channel_name(core: &Core, at: &Where) -> String {
    let label = core
        .db
        .with(|c| Ok(c.query_row("SELECT label FROM threads WHERE id = ?1", [at.thread_id], |r| r.get::<_, Option<String>>(0))?))
        .ok()
        .flatten()
        .map(|l| l.trim().trim_start_matches('#').to_owned())
        .filter(|l| !l.is_empty());
    label.unwrap_or_else(|| at.channel.clone())
}

static MARKS: Mutex<()> = Mutex::new(());

fn marks(core: &Core) -> BTreeMap<String, i64> {
    core.db.setting(MARK_KEY).ok().flatten().unwrap_or_default()
}

fn set_mark(core: &Core, channel: &str, at: i64) {
    let _guard = MARKS.lock().unwrap_or_else(|e| e.into_inner());
    let mut all = marks(core);
    all.insert(channel.to_owned(), at);
    if let Err(e) = core.db.set_setting(MARK_KEY, &all) {
        tracing::warn!("summarize: keeping the mark: {e:#}");
    }
}

/// The messages of the channel from `from` (ms) on, oldest first: up to `MAX_PAGES` pages back.
async fn since(pager: &dyn Pager, channel: &str, from: i64) -> anyhow::Result<Vec<HostMessage>> {
    let mut log = Vec::new();
    let mut before: Option<String> = None;
    for _ in 0..MAX_PAGES {
        let page = pager.page(channel, 100, before.as_deref()).await?;
        let Some(oldest) = page.last() else { break };
        let reached = oldest.timestamp_ms < from;
        before = Some(oldest.id.clone());
        log.extend(page.into_iter().filter(|m| m.timestamp_ms >= from));
        if reached {
            break;
        }
    }
    log.reverse();
    Ok(log)
}

/// `[YYYY-MM-DD HH:MM] name: text` for each message, as the old bot showed the log to the model.
fn render(log: &[HostMessage]) -> String {
    (log.iter())
        .filter(|m| !m.content.is_empty())
        .map(|m| format!("[{}] {}: {}", stamp(m.timestamp_ms), m.author_name, m.content))
        .collect::<Vec<_>>()
        .join("\n")
}

/// One request to the `smol` model at the lowest effort it serves; the text of its answer.
async fn ask(core: &Core, setup: &TurnSetup, label: &str, system: &str, log: &str) -> anyhow::Result<String> {
    let (model, _) = consolidate::model(core, setup)?;
    let effort = thinking::clamp(&model, &core.catalog.compat(&model), Effort::Low);
    let ctx = Context {
        system: vec![SystemBlock { text: system.into(), cache: None }],
        messages: vec![Message::User { content: vec![Content::Text { text: log.into() }], timestamp: now_ms() }],
        tools: vec![],
    };
    let opts = roles::background_opts(8_000, effort);
    let attribution = Attribution { thread_kind: label.into(), scope: None };
    let reply = agent::complete(core, core.llm.as_ref(), None, &model, &ctx, &opts, &attribution).await?;
    Ok(thread::visible_text(&reply))
}

async fn fetch(core: &Core, pager: &dyn Pager, call: &HostCall) -> String {
    let count = call.integer("count").unwrap_or(FETCH_DEFAULT).clamp(0, FETCH_MAX);
    run_fetch(core, pager, &call.into(), count).await
}

async fn run_fetch(core: &Core, pager: &dyn Pager, at: &Where, count: i64) -> String {
    let start = oldest(core, &at.channel);
    let mut cursor = start;
    let mut remaining = count;
    while remaining > 0 {
        let before = cursor.map(|id| id.to_string());
        let page = match pager.page(&at.channel, remaining.min(100) as u16, before.as_deref()).await {
            Ok(page) if !page.is_empty() => page,
            Ok(_) => break,
            Err(e) => {
                tracing::warn!("fetch: {e:#}");
                break;
            }
        };
        remaining -= page.len() as i64;
        cursor = page.last().and_then(|m| m.id.parse().ok());
        if let Err(e) = store(core, &at.channel, &page) {
            tracing::warn!("fetch: {e:#}");
            break;
        }
        if cursor.is_none() {
            break;
        }
    }
    let link = |id: i64| format!("https://discord.com/channels/{}/{}/{id}", at.guild.as_deref().unwrap_or("@me"), at.channel);
    match (oldest(core, &at.channel), start) {
        (None, _) => "メッセージ読み込み: なし".into(),
        (Some(now), None) => format!("メッセージ読み込み: {}", link(now)),
        (Some(now), Some(before)) => format!("メッセージ読み込み: {} → {}", link(now), link(before)),
    }
}

const LOG_TABLE: &str = "CREATE TABLE IF NOT EXISTS manami_log (
    channel TEXT NOT NULL, message_id INTEGER NOT NULL, user_id TEXT NOT NULL, user_name TEXT NOT NULL,
    timestamp_ms INTEGER NOT NULL, content TEXT NOT NULL, PRIMARY KEY (channel, message_id))";

/// The id of the oldest message of the channel in the log.
fn oldest(core: &Core, channel: &str) -> Option<i64> {
    core.db
        .with(|c| {
            c.execute_batch(LOG_TABLE)?;
            Ok(c.query_row("SELECT MIN(message_id) FROM manami_log WHERE channel = ?1", [channel], |r| r.get(0))?)
        })
        .ok()
        .flatten()
}

fn store(core: &Core, channel: &str, page: &[HostMessage]) -> anyhow::Result<()> {
    core.db.with(|c| {
        c.execute_batch(LOG_TABLE)?;
        let tx = c.transaction()?;
        for m in page {
            let Ok(id) = m.id.parse::<i64>() else { continue };
            tx.execute(
                "INSERT OR IGNORE INTO manami_log VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
                rusqlite::params![channel, id, m.author_id, m.author_name, m.timestamp_ms, m.content],
            )?;
        }
        Ok(tx.commit()?)
    })
}

/// At most Discord's 2,000 characters.
fn fit(text: &str) -> String {
    if text.chars().count() <= LIMIT {
        return text.to_owned();
    }
    let mut cut: String = text.chars().take(LIMIT - 1).collect();
    cut.push('…');
    cut
}

fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_millis() as i64)
}

/// `YYYY-MM-DD HH:MM` in JST, as the old log was shown.
fn stamp(ms: i64) -> String {
    let secs = ms.div_euclid(1000) + 9 * 3600;
    let (days, rest) = (secs.div_euclid(86_400), secs.rem_euclid(86_400));
    // Civil date from days since 1970-01-01 (H. Hinnant).
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = doy - (153 * mp + 2) / 5 + 1;
    let month = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = yoe + era * 400 + i64::from(month <= 2);
    format!("{year:04}-{month:02}-{day:02} {:02}:{:02}", rest / 3600, rest % 3600 / 60)
}

#[cfg(test)]
mod tests {
    use super::*;
    use ioti_core::agent::testutil;
    use ioti_router::{Catalog, ScriptedLlm};

    /// 2026-07-17T03:34:00Z, which is 12:34 in JST.
    const T0: i64 = 1_784_259_240_000;
    const MIN: i64 = 60_000;

    struct Fake(Vec<HostMessage>);

    impl Pager for Fake {
        fn page<'a>(
            &'a self,
            _: &'a str,
            limit: u16,
            before: Option<&'a str>,
        ) -> BoxFuture<'a, anyhow::Result<Vec<HostMessage>>> {
            let before = before.map_or(i64::MAX, |b| b.parse().unwrap());
            let mut all: Vec<_> = self.0.iter().filter(|m| m.id.parse::<i64>().unwrap() < before).cloned().collect();
            all.sort_by_key(|m| std::cmp::Reverse(m.id.parse::<i64>().unwrap()));
            all.truncate(limit as usize);
            Box::pin(async move { Ok(all) })
        }
    }

    fn msg(id: i64, bot: bool, name: &str, text: &str, at: i64) -> HostMessage {
        HostMessage {
            id: id.to_string(),
            author_id: if bot { "9" } else { "1" }.into(),
            author_name: name.into(),
            author_is_bot: bot,
            content: text.into(),
            timestamp_ms: at,
        }
    }

    fn setup() -> TurnSetup {
        TurnSetup {
            name: "まなみ".into(),
            title: String::new(),
            role_prompt: String::new(),
            model: "test/m".into(),
            effort: None,
            roles: Default::default(),
            soul: Default::default(),
            cwd: Default::default(),
            without: vec![],
        }
    }

    fn core(llm: Arc<ScriptedLlm>) -> (tempfile::TempDir, Arc<Core>) {
        let dir = tempfile::tempdir().unwrap();
        let catalog = Arc::new(Catalog::from_models(vec![testutil::model(10_000)]));
        let core = Core::open_in_memory(dir.path().to_path_buf(), llm, catalog).unwrap();
        (dir, core)
    }

    fn at() -> Where {
        Where { thread_id: 1, channel: "5".into(), guild: Some("7".into()) }
    }

    #[test]
    fn stamp_is_jst_to_the_minute() {
        assert_eq!(stamp(T0), "2026-07-17 12:34");
        assert_eq!(stamp(0), "1970-01-01 09:00");
    }

    #[test]
    fn answers_fit_discord() {
        assert_eq!(fit("あ"), "あ");
        let cut = fit(&"あ".repeat(3000));
        assert_eq!(cut.chars().count(), 2000);
        assert!(cut.ends_with('…'));
    }

    #[tokio::test]
    async fn imakita_sends_the_last_hour_to_the_model_with_the_matome_prompt() {
        let llm = Arc::new(ScriptedLlm::new([ScriptedLlm::text("## 目次\n- 昼ごはん")]));
        let (_d, core) = core(llm.clone());
        let pager = Fake(vec![
            msg(1, false, "宇田", "古い話", T0 - 90 * MIN),
            msg(2, false, "宇田", "お昼どうする？", T0 - 30 * MIN),
            msg(3, true, "まなみ", "ラーメンは？", T0 - 29 * MIN),
        ]);
        let out = make_matome(&core, &pager, &at(), Ok(setup()), None, T0).await;
        assert_eq!(out, "## 目次\n- 昼ごはん");
        let seen = llm.seen.lock().unwrap();
        assert_eq!(seen[0].system[0].text, MATOME_PROMPT);
        let Message::User { content, .. } = &seen[0].messages[0] else { panic!() };
        let Content::Text { text } = &content[0] else { panic!() };
        assert_eq!(text, "[2026-07-17 12:04] 宇田: お昼どうする？\n[2026-07-17 12:05] まなみ: ラーメンは？");
    }

    #[tokio::test]
    async fn imakita_minutes_set_the_range_and_no_log_is_said_so() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([ScriptedLlm::text("まとめ")])));
        let pager = Fake(vec![msg(1, false, "宇田", "古い話", T0 - 90 * MIN)]);
        assert_eq!(make_matome(&core, &pager, &at(), Ok(setup()), Some(60), T0).await, "まとめるログがないよ");
        assert_eq!(make_matome(&core, &pager, &at(), Ok(setup()), Some(0), T0).await, "まとめるログがないよ");
        assert_eq!(make_matome(&core, &pager, &at(), Ok(setup()), Some(120), T0).await, "まとめ");
    }

    #[tokio::test]
    async fn imakita_failure_is_empty_for_the_apology() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        let pager = Fake(vec![msg(2, false, "宇田", "やあ", T0 - MIN)]);
        // A model the catalog does not know, and no turn setup at all.
        let unknown = TurnSetup { model: "nope/x".into(), ..setup() };
        assert_eq!(make_matome(&core, &pager, &at(), Ok(unknown), None, T0).await, "");
        let none = Err(anyhow::anyhow!("no turn setup"));
        assert_eq!(make_matome(&core, &pager, &at(), none, None, T0).await, "");
    }

    fn talk(from: i64, n: i64, text: &str) -> Vec<HostMessage> {
        (0..n).map(|i| msg(from + i, false, "宇田", text, T0 - 100 * MIN + i * MIN)).collect()
    }

    const LONG: &str = "スピーカーを買い替えた話をしていて、Bluetooth の再接続が面倒だと感じている";

    #[tokio::test]
    async fn summarize_remembers_the_session_as_hearsay_and_moves_the_mark() {
        let llm = Arc::new(ScriptedLlm::new([ScriptedLlm::text("- 宇田がスピーカーの話をしていた\n")]));
        let (_d, core) = core(llm.clone());
        let pager = Fake(talk(10, 4, LONG));
        let out = run_summarize(&core, &pager, &at(), Ok(setup()), T0).await;
        assert_eq!(out, "「#5 の会話」を記憶したよ！");
        let memories = memory::list(&core, ScopeRef::ALL, None).unwrap();
        assert_eq!(memories.len(), 1);
        assert_eq!(memories[0].title, "#5 の会話");
        assert_eq!(memories[0].text, "（2026-07-17 10:54 ごろの会話）\n- 宇田がスピーカーの話をしていた");
        {
            let seen = llm.seen.lock().unwrap();
            assert!(seen[0].system[0].text.starts_with(MEMORY_SUMMARY_PROMPT));
            assert!(seen[0].system[0].text.ends_with("## このログのチャンネル\n#5"));
        }
        // The same range is not remembered twice.
        assert_eq!(run_summarize(&core, &pager, &at(), Ok(setup()), T0).await, "もう全部知ってるよ！");
        assert_eq!(memory::list(&core, ScopeRef::ALL, None).unwrap().len(), 1);
    }

    #[tokio::test]
    async fn summarize_skips_what_is_not_worth_it_and_still_moves_the_mark() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        let pager = Fake(talk(10, 8, "そうだね"));
        let out = run_summarize(&core, &pager, &at(), Ok(setup()), T0).await;
        assert_eq!(out, "記憶しなかったよ（人間の発言が短すぎる）。ここまでは要約済みにしておくね。");
        assert_eq!(run_summarize(&core, &pager, &at(), Ok(setup()), T0).await, "もう全部知ってるよ！");

        let commands = Fake((0..3).map(|i| msg(i + 1, false, "宇田", &format!("!dice {LONG}"), T0 - MIN)).collect());
        let (_d, core) = core_without_model();
        let out = run_summarize(&core, &commands, &at(), Ok(setup()), T0).await;
        assert!(out.contains("人間の発言が少なすぎる"), "{out}");

        let (_d, core) = core_without_model();
        let bots = Fake(vec![msg(1, true, "まなみ", LONG, T0 - MIN)]);
        let out = run_summarize(&core, &bots, &at(), Ok(setup()), T0).await;
        assert!(out.contains("人間の発言が少なすぎる"), "{out}");
    }

    fn core_without_model() -> (tempfile::TempDir, Arc<Core>) {
        core(Arc::new(ScriptedLlm::new([])))
    }

    #[tokio::test]
    async fn summarize_skip_from_the_model_remembers_nothing() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([ScriptedLlm::text(" SKIP ")])));
        let out = run_summarize(&core, &Fake(talk(10, 4, LONG)), &at(), Ok(setup()), T0).await;
        assert!(out.starts_with("記憶しなかったよ（モデルが記憶に値しないと判断した）"), "{out}");
        assert!(memory::list(&core, ScopeRef::ALL, None).unwrap().is_empty());
    }

    #[tokio::test]
    async fn summarize_failure_keeps_the_mark_for_a_retry() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        let pager = Fake(talk(10, 4, LONG));
        let unknown = TurnSetup { model: "nope/x".into(), ..setup() };
        let out = run_summarize(&core, &pager, &at(), Ok(unknown), T0).await;
        assert!(out.starts_with("あれー、要約に失敗しちゃった…… Error: "), "{out}");
        assert!(marks(&core).is_empty());
    }

    #[tokio::test]
    async fn summarize_takes_the_first_200_of_the_unsummarized() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([ScriptedLlm::text("- 要約")])));
        let pager = Fake((0..250).map(|i| msg(i + 1, false, "宇田", LONG, T0 - 600 * MIN + i * MIN)).collect());
        run_summarize(&core, &pager, &at(), Ok(setup()), T0).await;
        assert_eq!(marks(&core)["5"], T0 - 600 * MIN + 199 * MIN);
    }

    #[tokio::test]
    async fn fetch_walks_back_from_the_oldest_it_has() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        let pager = Fake((1..=250).map(|i| msg(i, false, "宇田", "x", i)).collect());
        let link = |i: i64| format!("https://discord.com/channels/7/5/{i}");
        // Nothing yet: the latest messages.
        let out = run_fetch(&core, &pager, &at(), 120).await;
        assert_eq!(out, format!("メッセージ読み込み: {}", link(131)));
        // Then those older than the oldest.
        let out = run_fetch(&core, &pager, &at(), 100).await;
        assert_eq!(out, format!("メッセージ読み込み: {} → {}", link(31), link(131)));
        // Less than asked is what there is.
        let out = run_fetch(&core, &pager, &at(), 1000).await;
        assert_eq!(out, format!("メッセージ読み込み: {} → {}", link(1), link(31)));
        let count: i64 = core.db.with(|c| Ok(c.query_row("SELECT COUNT(*) FROM manami_log", [], |r| r.get(0))?)).unwrap();
        assert_eq!(count, 250);
    }

    #[tokio::test]
    async fn fetch_of_nothing_says_none() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        let out = run_fetch(&core, &Fake(vec![]), &at(), 100).await;
        assert_eq!(out, "メッセージ読み込み: なし");
        let dm = Where { guild: None, ..at() };
        let out = run_fetch(&core, &Fake(vec![msg(4, false, "宇田", "x", 1)]), &dm, 0).await;
        assert_eq!(out, "メッセージ読み込み: なし");
        let out = run_fetch(&core, &Fake(vec![msg(4, false, "宇田", "x", 1)]), &dm, 5).await;
        assert_eq!(out, "メッセージ読み込み: https://discord.com/channels/@me/5/4");
    }

    #[test]
    fn the_options_are_the_old_ones() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        register(&core).unwrap();
    }
}
