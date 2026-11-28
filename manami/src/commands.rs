//! udamanami's commands outside the LLM, in core's input hook (`platform::InputHook`, design-platform-abstraction 5):
//! `!` commands (dice, calc and its variables, isprime, bf, help, ping, the relay channel) and the relay (代筆) of DMs.
//!
//! - A DM that does not start with `!` is relayed to the writer's channel (`!channel`, else `Config::default_channel`),
//!   except one starting with `/` (core's commands for the owners).
//! - In a server, a message is a command when it starts with `!` after an optional 「まなみ」. Discord only sends the
//!   text of messages that mention the bot (ioti-discord asks for no MESSAGE_CONTENT), so there it takes
//!   `@まなみ !dice`. An unknown `!` command is read as dice (`!2d6`), as before.
//! - A channel whose mode is `off` is left to core. Everything else passes on to the conversation.
//!
//! The hook only sorts; the command runs on a blocking task and answers with `platform::send_text`, so a slow `!bf`
//! does not hold the messages. The variables (`VARS_KEY`) and the relay channels (`ROOMS_KEY`) are settings of the
//! Core's database.

use std::collections::{BTreeMap, HashMap};
use std::sync::{Arc, Mutex, Weak};

use ioti_core::Core;
use ioti_core::platform::{self, Address, HookResult, Incoming, InputHook, Mode};
use nom::Finish as _;
use serde::{Deserialize, Serialize};

use crate::calculator::{self, EvalContext, EvalResult};
use crate::host::Config;
use crate::parser::{Dice, parse_dice};

mod allowreply;
mod calcsay;
mod cclemon;
mod channel;
mod chat;
mod clear;
mod jail;
mod history;
mod slash;
mod unjail;

const VARS_KEY: &str = "manami_vars";
const ROOMS_KEY: &str = "manami_rooms";
/// The variable `!calc` binds without keeping it.
const VAR_DEFAULT: &str = "_";

#[derive(Clone, Debug, Serialize, Deserialize)]
struct Var {
    value: EvalResult,
    /// Who defined it, as shown then.
    author: String,
}

/// Serializes read-modify-write of the two settings.
static SETTINGS: Mutex<()> = Mutex::new(());

#[derive(Clone)]
struct Manami {
    core: Weak<Core>,
    /// Shared by every clone (the hook, the slash commands): a variable bound by one is seen by the others.
    vars: Arc<EvalContext>,
    default_channel: Option<String>,
}

pub fn register(core: &Arc<Core>, config: &Config) {
    let vars = Arc::new(EvalContext::new());
    for (name, v) in stored::<Var>(core, VARS_KEY) {
        vars.insert(name, v.value);
    }
    let hook = Manami {
        core: Arc::downgrade(core),
        vars,
        default_channel: config.default_channel.clone(),
    };
    if let Err(e) = slash::register(core, &hook) {
        tracing::warn!("slash commands: {e:#}");
    }
    let debug_channel = config.debug_channel.clone();
    let results = [
        ("/jail and /unjail", jail::register(core, debug_channel)),
        ("/allowreply", allowreply::register(core)),
        ("/clear", clear::register(core)),
        ("/calcsay", calcsay::register(core, &hook)),
        ("/channel", channel::register(core, &hook)),
        ("/cclemon", cclemon::register(core)),
        ("/imakita, /summarize and /fetch", history::register(core)),
    ];
    for (name, result) in results {
        if let Err(e) = result {
            tracing::warn!("{name}: {e:#}");
        }
    }
    platform::set_hook(core, Arc::new(hook));
}

fn stored<T: serde::de::DeserializeOwned>(core: &Core, key: &str) -> BTreeMap<String, T> {
    match core.db.setting(key) {
        Ok(m) => m.unwrap_or_default(),
        Err(e) => {
            tracing::warn!("setting {key}: {e:#}");
            BTreeMap::new()
        }
    }
}

fn edit<T: Serialize + serde::de::DeserializeOwned>(
    core: &Core,
    key: &str,
    f: impl FnOnce(&mut BTreeMap<String, T>),
) -> anyhow::Result<()> {
    let _g = SETTINGS.lock().unwrap();
    let mut m = stored(core, key);
    f(&mut m);
    core.db.set_setting(key, &m)
}

/// What the hook does with a message.
#[derive(Debug, PartialEq)]
enum Action {
    Pass,
    /// A command: its name and the rest.
    Command(String, String),
    Relay(String),
    /// Nothing to do, and not for the conversation either (an empty DM).
    Drop,
}

fn sort(text: &str, dm: bool) -> Action {
    let text = text.trim();
    let rest = if dm {
        text
    } else {
        let called = text
            .strip_prefix("まなみちゃん")
            .or_else(|| text.strip_prefix("まなみ"))
            .unwrap_or(text);
        called.trim_start()
    };
    if let Some(cmd) = rest.strip_prefix('!') {
        let cmd = cmd.trim_start();
        let (name, args) = cmd.split_once(char::is_whitespace).unwrap_or((cmd, ""));
        return Action::Command(name.to_string(), args.trim().to_string());
    }
    match (dm, text) {
        (false, _) => Action::Pass,
        (true, t) if t.starts_with('/') => Action::Pass,
        (true, "") => Action::Drop,
        (true, t) => Action::Relay(t.to_string()),
    }
}

/// Who asked and where.
struct Asker {
    id: String,
    name: String,
}

/// What a command answers: in the same channel, and (`!calcsay`) in the asker's relay channel.
#[derive(Debug, Default, PartialEq)]
struct Out {
    here: Option<String>,
    relay: Option<String>,
}

fn here(text: impl Into<String>) -> Out {
    Out {
        here: Some(text.into()),
        relay: None,
    }
}

impl InputHook for Manami {
    fn on_input(&self, bot_id: i64, platform: &str, msg: &Incoming, mode: Option<Mode>) -> HookResult {
        if mode == Some(Mode::Off) {
            return HookResult::Pass;
        }
        let action = sort(&msg.text, msg.channel.group.is_none());
        if action == Action::Pass {
            return HookResult::Pass;
        }
        let Some(core) = self.core.upgrade() else {
            return HookResult::Pass;
        };
        let asker = Asker {
            id: msg.author.id.clone(),
            name: msg.author.name.clone(),
        };
        let me = self.clone();
        let platform = platform.to_string();
        let channel = msg.channel.address.clone();
        let task = core.clone();
        let sender = core.clone();
        core.spawn(async move {
            let out = tokio::task::spawn_blocking(move || match action {
                Action::Command(name, args) => me.run(&task, &asker, &name, &args),
                Action::Relay(text) => me.relay(&task, &asker, text),
                Action::Pass | Action::Drop => Out::default(),
            })
            .await;
            let out = match out {
                Ok(o) => o,
                Err(e) => here(format!("エラーだよ！ ({e})")),
            };
            send(&sender, bot_id, &platform, channel, &out).await;
        });
        HookResult::Handled(None)
    }
}

async fn send(core: &Core, bot_id: i64, platform: &str, channel: String, out: &Out) {
    if let Some((to, text)) = out.relay.as_ref().and_then(|r| r.split_once('\n')) {
        let to = Address {
            channel: address(bot_id, to),
            reply_to: None,
        };
        if let Err(e) = platform::send_text(core, bot_id, platform, &to, text).await {
            tracing::warn!("relay: {e:#}");
        }
    }
    if let Some(text) = &out.here {
        let to = Address {
            channel,
            reply_to: None,
        };
        if let Err(e) = platform::send_text(core, bot_id, platform, &to, text).await {
            tracing::warn!("command answer: {e:#}");
        }
    }
}

/// ioti-discord's address of a channel of the bot (`<bot id>/<channel id>`, its `address`, which it does not export).
fn address(bot_id: i64, channel: &str) -> String {
    format!("{bot_id}/{channel}")
}

/// One of udamanami's start greetings in `channel`.
pub async fn greet(core: &Core, bot_id: i64, channel: &str) {
    const HELLO: &[&str] = &[
        "おはようっ！",
        "おはよーっ！！",
        "おーはよっ！",
        "おはよーっ、みんな！",
        "やっほー！",
        "やっほーっ！",
        "ふわぁ、今日もがんばるよー！",
        "ふわ〜あ、今日もがんばろー！",
        "おはよっ、今日もがんばろうねー！",
        "あれっ？　寝ちゃってた？",
        "むにゃ、寝ちゃってたぁ……",
        "おすし買ってきたよー！",
        "ピザ買ってきたよー！",
        "たーだいまーっ！",
        "まなみちゃん、参上！",
        "おはよう、みんな！",
        "だれかいるー？",
        "まなみは元気ですっ！　あれ……？",
    ];
    let hello = HELLO[rand::random_range(0..HELLO.len())];
    let to = Address {
        channel: address(bot_id, channel),
        reply_to: None,
    };
    if let Err(e) = platform::send_text(core, bot_id, ioti_discord::NAME, &to, hello).await {
        tracing::warn!("greeting: {e:#}");
    }
}

/// name, aliases, usage, description (`!help`).
const COMMANDS: &[(&str, &[&str], &str, &str)] = &[
    ("help", &["たすけて", "助けて"], "!help", "まなみの自己紹介だよ！"),
    ("ping", &[], "!ping", "起きてたらお返事するね！"),
    ("dice", &[], "![n]d<m> [<=> k]", "m面ダイスをn回振るよ！"),
    ("calc", &[], "!calc <expr>", "数式を計算するよ！"),
    ("calcsay", &[], "!calcsay <expr>", "calcの結果を代筆先に送信するよ！"),
    ("var", &[], "!var <name>=<expr>", "calcで使える変数を定義するよ！"),
    ("varbulk", &[], "!varbulk a=1; b=2", ";区切りで複数の変数を一度に定義するよ！"),
    ("deletevar", &[], "!deletevar <names>", "定義した変数を消去するよ！"),
    ("listvar", &[], "!listvar", "定義された変数の一覧を表示するよ！"),
    ("isprime", &[], "!isprime <n>", "nが素数かどうかを判定するよ！"),
    ("bf", &[], "!bf <code> [input]", "まなみはいんたぷりた？　なんだよ！"),
    ("channel", &[], "!channel [#channel]", "代筆先のチャンネルを指定するよ！"),
];

/// `usage` and `description` rows, the usages padded to one column.
fn rows<'a>(rows: impl Iterator<Item = (&'a str, &'a str)> + Clone) -> String {
    let width = rows.clone().map(|r| r.0.chars().count() + 1).max().unwrap_or(0).max(21);
    (rows.map(|(usage, desc)| format!("{usage}{}{desc}", " ".repeat(width - usage.chars().count())))).collect::<Vec<_>>().join("\n")
}

fn help() -> String {
    format!(
        "# まなみの自己紹介だよ！\n\
         ## 代筆機能があるよ！\nまなみは代筆ができるよ！　DMに送ってもらったメッセージを`!channel`で指定されたチャンネルに転送するよ！\n\
         ## おはなしもできるよ！\nサーバーではまなみにメンションして話しかけてね！\n\
         ## まなみはスラッシュコマンドに対応しているよ！\n```\n{}\n```\n\
         ## コマンドもあるよ！\nサーバーでは `@まなみ !dice` みたいにメンションしてから使ってね！\n```\n{}\n```",
        rows(slash::USAGES.iter().copied()),
        rows(COMMANDS.iter().map(|c| (c.2, c.3)))
    )
}

impl Manami {
    fn run(&self, core: &Core, asker: &Asker, name: &str, args: &str) -> Out {
        let name = (COMMANDS.iter())
            .find(|c| c.0 == name || c.1.contains(&name))
            .map_or(name, |c| c.0);
        match name {
            "help" => here(help()),
            "ping" => here("いるよー！"),
            "dice" => here(dice(if args.is_empty() { "1d6" } else { args })),
            "calc" => here(self.bind(core, asker, VAR_DEFAULT, args)),
            "calcsay" => self.calcsay(core, asker, args),
            "var" => here(self.set_var(core, asker, args)),
            "varbulk" => here(self.varbulk(core, asker, args)),
            "deletevar" => here(self.delete_vars(core, args)),
            "listvar" => here(list_vars(core)),
            "isprime" => here(match args.parse::<u64>() {
                Ok(n) => isprime(n),
                Err(_) => "わかんないよ".to_string(),
            }),
            "bf" => {
                let (code, input) = args.split_once(char::is_whitespace).unwrap_or((args, ""));
                here(bf(code, input.trim()))
            }
            "channel" => here(self.channel(core, asker, args)),
            // `!2d6`: an unknown command is read as dice, as before.
            _ => here(dice(&format!("{name} {args}"))),
        }
    }

    fn room(&self, core: &Core, asker: &Asker) -> Option<String> {
        stored::<String>(core, ROOMS_KEY)
            .remove(&asker.id)
            .or_else(|| self.default_channel.clone())
    }

    fn relay(&self, core: &Core, asker: &Asker, text: String) -> Out {
        match self.room(core, asker) {
            Some(room) => Out {
                here: None,
                relay: Some(format!("{room}\n{text}")),
            },
            None => here("代筆先が決まってないよ！　`!channel #チャンネル` で決めてね"),
        }
    }

    fn channel(&self, core: &Core, asker: &Asker, args: &str) -> String {
        let id = args.trim().trim_start_matches("<#").trim_end_matches('>');
        if id.is_empty() {
            return match self.room(core, asker) {
                Some(room) => format!("今は<#{room}>で代筆してるよ"),
                None => "代筆先はまだ決まってないよ".to_string(),
            };
        }
        if id.parse::<u64>().is_err() {
            return "チャンネルを `#チャンネル` の形で指定してね".to_string();
        }
        match edit::<String>(core, ROOMS_KEY, |m| {
            m.insert(asker.id.clone(), id.to_string());
        }) {
            Ok(()) => format!("送信先を<#{id}>に設定したよ"),
            Err(e) => {
                tracing::warn!("relay channel: {e:#}");
                "送信先の設定に失敗しちゃった……もう一回試してみて".to_string()
            }
        }
    }

    fn calcsay(&self, core: &Core, asker: &Asker, expr: &str) -> Out {
        let Some(room) = self.room(core, asker) else {
            return here("代筆先が決まってないよ！　`!channel #チャンネル` で決めてね");
        };
        match calculator::eval_from_str(expr, &self.vars) {
            Ok(v) => {
                let result = calculator::val_as_str(&v);
                Out {
                    here: Some(format!("代筆先に「{result}」を送ったよ")),
                    relay: Some(format!("{room}\n{result}")),
                }
            }
            Err(e) => here(format!("{e} ……だってさ。")),
        }
    }

    /// `name=expr`, or a bare expression for `_`.
    fn set_var(&self, core: &Core, asker: &Asker, input: &str) -> String {
        match input.split_once('=') {
            Some((name, expr))
                if !name.trim().is_empty() && name.trim().chars().all(|c| c.is_ascii_alphanumeric()) =>
            {
                self.bind(core, asker, name.trim(), expr.trim())
            }
            _ => self.bind(core, asker, VAR_DEFAULT, input),
        }
    }

    fn varbulk(&self, core: &Core, asker: &Asker, input: &str) -> String {
        let input = input.trim();
        let input = (input.strip_prefix("```"))
            .and_then(|s| s.strip_suffix("```"))
            .map(|s| s.trim_start_matches(|c: char| c.is_ascii_alphanumeric()))
            .unwrap_or(input);
        let results: Vec<String> = (input.split(';'))
            .filter(|s| !s.trim().is_empty())
            .map(|s| self.set_var(core, asker, s.trim()))
            .collect();
        if results.is_empty() {
            "定義する変数がなかったよ".to_string()
        } else {
            results.join("\n")
        }
    }

    /// Evaluates `expr` and binds it to `var`, kept unless it is `_`.
    fn bind(&self, core: &Core, asker: &Asker, var: &str, expr: &str) -> String {
        match calculator::eval_from_str(expr, &self.vars) {
            Ok(value) => {
                if var != VAR_DEFAULT {
                    let v = Var {
                        value: value.clone(),
                        author: asker.name.clone(),
                    };
                    if let Err(e) = edit(core, VARS_KEY, |m| {
                        m.insert(var.to_string(), v);
                    }) {
                        tracing::warn!("variable {var}: {e:#}");
                    }
                }
                let shown = calculator::val_as_str(&value);
                self.vars.insert(var.to_string(), value);
                shown
            }
            Err(e) => format!("{e} ……だってさ。"),
        }
    }

    fn delete_vars(&self, core: &Core, names: &str) -> String {
        let names: Vec<&str> = names.split_whitespace().collect();
        if names.is_empty() {
            return "消去する変数名を指定してね".to_string();
        }
        if let Err(e) = edit::<Var>(core, VARS_KEY, |m| {
            for n in &names {
                m.remove(*n);
            }
        }) {
            tracing::warn!("deleting variables: {e:#}");
        }
        (names.iter())
            .map(|n| {
                self.vars.remove(&n.to_string());
                format!("変数 `{n}` を削除したよ！")
            })
            .collect::<Vec<_>>()
            .join("\n")
    }
}

fn list_vars(core: &Core) -> String {
    let vars = stored::<Var>(core, VARS_KEY);
    if vars.is_empty() {
        return "変数はないよ！".to_string();
    }
    let w = vars.keys().map(String::len).max().unwrap_or(0).max(7);
    let mut out = format!("```\n {:<w$}    author\n─{:─<w$}────────────────\n", "varname", "");
    for (k, v) in &vars {
        out.push_str(&format!(" {k:<w$}    {}\n", v.author));
    }
    out.push_str("```");
    out
}

fn dice(input: &str) -> String {
    let Dice { num, dice, cmp } = match parse_dice(input.trim()).finish() {
        Ok((_, d)) => d,
        Err(nom::error::Error {
            code: nom::error::ErrorKind::MapRes,
            ..
        }) => return "数字がおかしいよ".to_string(),
        Err(_) => return "しらないコマンドだよ".to_string(),
    };
    if num > 1_000_000 {
        return "そんないっぱい振れないよ".to_string();
    }
    if num == 0 {
        return "じゃあ振らないよ".to_string();
    }
    if dice == 0 {
        return "数字がおかしいよ".to_string();
    }
    let rolls: Vec<u64> = (0..num).map(|_| rand::random_range(1..=dice)).collect();
    let sum: u128 = rolls.iter().map(|&r| u128::from(r)).sum();
    let mut out = format!("{num}D{dice} -> {sum}");
    let items = format!(
        " ({})",
        rolls.iter().map(u64::to_string).collect::<Vec<_>>().join(", ")
    );
    if dice > 1 && items.len() <= 100 {
        out.push_str(&items);
    }
    if let Some((op, operand)) = cmp {
        let ok = if op.cmp(sum, operand) { "OK" } else { "NG" };
        out.push_str(&format!(" {op} {operand} -> {ok}"));
    }
    out
}

fn isprime(n: u64) -> String {
    let mut factors = Vec::new();
    let mut m = n;
    let mut p = 2;
    while n > 1 && u128::from(p) * u128::from(p) <= u128::from(m) {
        while m.is_multiple_of(p) {
            m /= p;
            factors.push(p);
        }
        p += if p == 2 { 1 } else { 2 };
    }
    if n > 1 && m != 1 {
        factors.push(m);
    }
    let tail = if factors.len() == 1 {
        "素数だよ！".to_string()
    } else if factors.is_empty() {
        "素数じゃないよ。あたりまえでしょ？".to_string()
    } else {
        format!("素数じゃないよ。素因数は{factors:?}だよ。")
    };
    format!("{n}は{tail}")
}

/// Brainfuck with udamanami's limits: 1,024 cells (wrapping), at most 1,024 rounds of a loop in a row.
fn bf(code: &str, input: &str) -> String {
    const CELLS: usize = 1024;
    const MAX_ROUNDS: usize = 1024;
    let code: Vec<char> = code.chars().filter(|c| "<>+-.,[]".contains(*c)).collect();
    let mut jumps = HashMap::new();
    let mut open = Vec::new();
    for (i, c) in code.iter().enumerate() {
        match c {
            '[' => open.push(i),
            ']' => match open.pop() {
                Some(j) => {
                    jumps.insert(i, j);
                    jumps.insert(j, i);
                }
                None => return "かっこが閉じてないよ！".to_string(),
            },
            _ => {}
        }
    }
    if !open.is_empty() {
        return "かっこが閉じてないよ！".to_string();
    }
    let mut mem = vec![0u8; CELLS];
    let (mut pc, mut ptr, mut rounds) = (0, 0usize, 0);
    let mut input = input.chars();
    let mut out = String::new();
    while pc < code.len() {
        match code[pc] {
            '>' => ptr = (ptr + 1) % CELLS,
            '<' => ptr = (ptr + CELLS - 1) % CELLS,
            '+' => mem[ptr] = mem[ptr].wrapping_add(1),
            '-' => mem[ptr] = mem[ptr].wrapping_sub(1),
            '.' => out.push(mem[ptr] as char),
            ',' => mem[ptr] = input.next().map_or(0, |c| u8::try_from(c).unwrap_or(b'?')),
            '[' if mem[ptr] == 0 => pc = jumps[&pc],
            ']' if mem[ptr] != 0 => {
                rounds += 1;
                if rounds > MAX_ROUNDS {
                    return "ループが多すぎるよ！　無限ループじゃない？".to_string();
                }
                pc = jumps[&pc];
            }
            ']' => rounds = 0,
            _ => {}
        }
        pc += 1;
    }
    let lines: Vec<&str> = out.split('\n').collect();
    if out.is_empty() {
        "出力はなかったよ！".to_string()
    } else if lines.len() > 16 {
        format!(
            "```\n{}\n...のこり{}行は省略しちゃうね！\n```",
            lines[..16].join("\n"),
            lines.len() - 16
        )
    } else if out.chars().count() > 1960 {
        let head: String = out.chars().take(1960).collect();
        format!(
            "```\n{head}\n...のこり{}文字は省略しちゃうね！\n```",
            out.chars().count() - 1960
        )
    } else {
        format!("```\n{out}\n```")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cmd(name: &str, args: &str) -> Action {
        Action::Command(name.into(), args.into())
    }

    #[test]
    fn dms_are_relayed_unless_a_command() {
        assert_eq!(sort("こんにちは", true), Action::Relay("こんにちは".into()));
        assert_eq!(sort("!dice 2d6", true), cmd("dice", "2d6"));
        assert_eq!(sort("/compact", true), Action::Pass);
        assert_eq!(sort("  ", true), Action::Drop);
    }

    #[test]
    fn in_a_server_only_bang_is_a_command() {
        assert_eq!(sort("!2d6", false), cmd("2d6", ""));
        assert_eq!(sort("まなみ !help", false), cmd("help", ""));
        assert_eq!(sort("まなみちゃん!calc 1+2", false), cmd("calc", "1+2"));
        assert_eq!(sort("まなみ、元気？", false), Action::Pass);
        assert_eq!(sort("こんにちは", false), Action::Pass);
    }

    #[test]
    fn dice_rolls_and_compares() {
        let r = dice("3d1 >= 3");
        assert_eq!(r, "3D1 -> 3 >= 3 -> OK");
        assert!(dice("2d6").starts_with("2D6 -> "));
        assert_eq!(dice("0d6"), "じゃあ振らないよ");
        assert_eq!(dice("1d0"), "数字がおかしいよ");
        assert_eq!(dice("hello"), "しらないコマンドだよ");
    }

    #[test]
    fn isprime_factors() {
        assert_eq!(isprime(7), "7は素数だよ！");
        assert_eq!(isprime(12), "12は素数じゃないよ。素因数は[2, 2, 3]だよ。");
        assert_eq!(isprime(1), "1は素数じゃないよ。あたりまえでしょ？");
        assert_eq!(isprime(2), "2は素数だよ！");
    }

    #[test]
    fn bf_runs_and_stops_endless_loops() {
        let hi = "++++++++[>+++++++++<-]>.+.";
        assert_eq!(bf(hi, ""), "```\nHI\n```");
        assert_eq!(bf(",.", "A"), "```\nA\n```");
        assert_eq!(bf("+[]", ""), "ループが多すぎるよ！　無限ループじゃない？");
        assert_eq!(bf("[", ""), "かっこが閉じてないよ！");
        assert_eq!(bf("-.", "").chars().count(), 9);
    }

    pub(super) fn manami(core: &Arc<Core>) -> Manami {
        Manami {
            core: Arc::downgrade(core),
            vars: Arc::new(EvalContext::new()),
            default_channel: Some("100".into()),
        }
    }

    pub(super) fn core() -> (tempfile::TempDir, Arc<Core>) {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        )
        .unwrap();
        (dir, core)
    }

    fn asker() -> Asker {
        Asker {
            id: "42".into(),
            name: "naot".into(),
        }
    }

    #[test]
    fn variables_are_kept_and_listed() {
        let (_d, core) = core();
        let m = manami(&core);
        let a = asker();
        assert_eq!(m.run(&core, &a, "var", "x = 1 + 2").here.unwrap(), "3");
        assert_eq!(m.run(&core, &a, "calc", "x * 2").here.unwrap(), "6");
        assert!(m.run(&core, &a, "listvar", "").here.unwrap().contains("naot"));
        assert_eq!(stored::<Var>(&core, VARS_KEY).len(), 1);
        m.run(&core, &a, "deletevar", "x");
        assert_eq!(m.run(&core, &a, "listvar", "").here.unwrap(), "変数はないよ！");
    }

    #[test]
    fn relay_goes_to_the_chosen_channel() {
        let (_d, core) = core();
        let m = manami(&core);
        let a = asker();
        assert_eq!(m.relay(&core, &a, "やあ".into()).relay.unwrap(), "100\nやあ");
        m.run(&core, &a, "channel", "<#200>");
        assert_eq!(m.relay(&core, &a, "やあ".into()).relay.unwrap(), "200\nやあ");
        let say = m.run(&core, &a, "calcsay", "1+1");
        assert_eq!(say.relay.unwrap(), "200\n2");
        assert_eq!(m.run(&core, &a, "たすけて", "").here.unwrap(), help());
    }
}
