//! `/imakita`: the last `minutes` (default 60) of a channel, read back through Discord (`HostCall::rest`,
//! `Rest::messages`; no log is kept) and summarized once with a table of contents.
//!
//! The model is the `smol` role of the conversation of the channel (the bot's own model without one) at the lowest
//! effort it serves, like the old `default_model` with `low`. Answers are cut to Discord's 2,000 characters.

use std::collections::BTreeMap;
use std::sync::Arc;

use futures::future::BoxFuture;
use ioti_core::agent::{self, Attribution};
use ioti_core::{Core, TurnSetup, consolidate, roles, thread};
use ioti_discord::{HostCall, HostCommand, HostMessage, HostOption, OptionKind, Rest};
use ioti_router::{Content, Context, Effort, Message, SystemBlock, thinking};

/// Discord's limit on a message.
const LIMIT: usize = 2000;
const MINUTES_DEFAULT: i64 = 60;
/// Pages (of 100 messages) read back for one command; a longer stretch is cut at the oldest page read.
const MAX_PAGES: usize = 10;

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
    channel: String,
}

impl From<&HostCall> for Where {
    fn from(c: &HostCall) -> Self {
        Self { channel: c.channel_id.clone() }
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
        Where { channel: "5".into() }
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

    #[test]
    fn the_options_are_the_old_ones() {
        let (_d, core) = core(Arc::new(ScriptedLlm::new([])));
        register(&core).unwrap();
    }
}
