//! The slash commands of the calculator and the toys: `/calc`, `/var`, `/varbulk`, `/deletevar`, `/listvar`, `/dice`,
//! `/isprime`, `/bf`, `/ping` and `/help`. Each does what its `!` twin does (`Manami::run`), on the same variables.
//!
//! A host command takes string options and answers one string, so what Discord checked for the old slash commands
//! (integer options and their ranges) is checked here, and the answers are the plain text of the `!` commands.
//! The variable's author is the asker's display name (`speakers.name`, else the user id).

use std::collections::HashMap;

use futures::future::BoxFuture;
use ioti_core::Core;
use ioti_discord::{HostCall, HostCommand, HostOption};

use super::{Asker, Manami, VAR_DEFAULT, dice};

/// Usage and description of each slash command, for `/help`.
pub(super) const USAGES: &[(&str, &str)] = &[
    ("/help", "ヘルプを表示するよ！"),
    ("/ping", "起きてたらお返事するね！"),
    ("/dice [literal]", "サイコロを振るよ！　ex. 2d6 <= 9"),
    ("/calc <expr>", "数式を計算するよ！"),
    ("/var <name> <expr>", "calcで使える変数を定義するよ！"),
    ("/varbulk <definitions>", ";区切りで複数の変数を一度に定義するよ！"),
    ("/deletevar <names>", "定義した変数を消去するよ！"),
    ("/listvar", "定義された変数の一覧を表示するよ！"),
    ("/isprime <n>", "nが素数かどうかを判定するよ！"),
    ("/bf <code> [input]", "まなみはいんたぷりた？　なんだよ！"),
    ("/jail <user> [term]", "不届き者を収監して 見せます・袋とじ・管理 以外のカテゴリで喋れなくするよ！"),
    ("/unjail <user>", "収監を解除するよ！"),
    ("/allowreply [rate]", "まなみがこのチャンネルで自分から話に参加する確率を設定するよ！"),
    ("/clear", "チャンネルの会話ログを忘れるよ！"),
    ("/calcsay <expr>", "calcの結果を代筆先に送信するよ！"),
    ("/channel <channel>", "代筆先のチャンネルを指定するよ！"),
    ("/cclemon <opponent>", "CCレモンをするよ！"),
    ("/imakita [minutes]", "今北産業"),
    ("/summarize", "直近の会話を要約して記憶する"),
    ("/fetch [count]", "覚えているのより古いメッセージを取得するよ！"),
    ("/model [name]", "まなみのモデルを変える"),
    ("/effort [level]", "まなみの reasoning effort を変える"),
];

type Options = HashMap<String, String>;
type Run = fn(&Manami, &Core, &Asker, &Options) -> String;

pub(super) fn opt(name: &str, description: &str, required: bool) -> HostOption {
    HostOption {
        name: name.into(),
        description: description.into(),
        required,
        choices: Vec::new(),
        ..Default::default()
    }
}

fn get<'a>(o: &'a Options, name: &str) -> &'a str {
    o.get(name).map_or("", String::as_str)
}

type Entry = (&'static str, &'static str, Vec<HostOption>, Run);

fn table() -> Vec<Entry> {
    let operator = HostOption {
        choices: [">", ">=", "<", "<=", "=", "!="].map(|s| (s.to_string(), s.to_string())).into(),
        ..opt("operator", "比較方法", false)
    };
    vec![
        ("ping", "起きてたらお返事するね！", vec![], |m, c, a, _| m.run(c, a, "ping", "").here.unwrap_or_default()),
        ("help", "ヘルプを表示するよ！", vec![], |m, c, a, _| m.run(c, a, "help", "").here.unwrap_or_default()),
        (
            "calc",
            "数式を計算するよ！",
            vec![opt("expr", "数式", true)],
            |m, c, a, o| m.bind(c, a, VAR_DEFAULT, get(o, "expr")),
        ),
        (
            "var",
            "calcで使える変数を定義するよ！",
            vec![opt("name", "変数名", true), opt("expr", "式", true)],
            |m, c, a, o| m.bind(c, a, get(o, "name"), get(o, "expr")),
        ),
        (
            "varbulk",
            ";区切りで複数の変数を一度に定義するよ！",
            vec![opt("definitions", "name=expr を ; で区切って並べてね（コードブロックも可）", true)],
            |m, c, a, o| m.varbulk(c, a, get(o, "definitions")),
        ),
        (
            "deletevar",
            "定義した変数を消去するよ！",
            vec![opt("names", "消去する変数名（空白区切りで複数指定できるよ）", true)],
            |m, c, _, o| m.delete_vars(c, get(o, "names")),
        ),
        ("listvar", "定義された変数の一覧を表示するよ！", vec![], |_, c, _, _| super::list_vars(c)),
        (
            "dice",
            "サイコロを振るよ！　ex. 2d6 <= 9",
            vec![
                opt("literal", "ex. 2d6 <= 9", false),
                opt("num", "振るサイコロの数", false),
                opt("dice", "サイコロの面の数", false),
                operator,
                opt("operand", "比較する値", false),
            ],
            |_, _, _, o| dice(&dice_input(o)),
        ),
        (
            "isprime",
            "nが素数かどうかを判定するよ！",
            vec![opt("n", "判定したい数字", true)],
            |_, _, _, o| match get(o, "n").trim().parse::<u64>() {
                Ok(n) => super::isprime(n),
                Err(_) => "わかんないよ".to_string(),
            },
        ),
        (
            "bf",
            "Brainfuckを実行するよ",
            vec![opt("code", "Brainfuckのコード", true), opt("input", "入力する文字列", false)],
            |_, _, _, o| super::bf(get(o, "code"), get(o, "input")),
        ),
    ]
}

pub(super) fn register(core: &Core, m: &Manami) -> anyhow::Result<()> {
    for (name, description, options, run) in table() {
        let m = m.clone();
        ioti_discord::add_command(
            core,
            HostCommand {
                name: name.into(),
                description: description.into(),
                options,
                run: std::sync::Arc::new(move |call| answer(m.clone(), run, call)),
            },
        )?;
    }
    Ok(())
}

/// `/dice`: the literal if given, else `<num>d<dice>` (1d6 by default) and the comparison when both its parts are given.
/// A part that is not a number makes the input one the parser refuses.
fn dice_input(o: &Options) -> String {
    let literal = get(o, "literal").trim();
    if !literal.is_empty() {
        return literal.to_string();
    }
    let part = |name: &str, default: &str| match get(o, name).trim() {
        "" => default.to_string(),
        s => s.to_string(),
    };
    let mut input = format!("{}d{}", part("num", "1"), part("dice", "6"));
    let (operator, operand) = (get(o, "operator"), get(o, "operand").trim());
    if !operator.is_empty() && !operand.is_empty() {
        input.push_str(&format!(" {operator} {operand}"));
    }
    input
}

/// The name the asker showed last, else the user id.
pub(super) fn asker(core: &Core, user_id: String) -> Asker {
    let name = core
        .db
        .with(|c| {
            Ok(c.query_row(
                "SELECT name FROM speakers WHERE platform = ?1 AND external_id = ?2",
                [ioti_discord::NAME, &user_id],
                |r| r.get::<_, String>(0),
            )?)
        })
        .ok()
        .filter(|n| !n.is_empty())
        .unwrap_or_else(|| user_id.clone());
    Asker { id: user_id, name }
}

/// Runs on a blocking task: `/bf` and `/isprime` can take a while, and the settings are read synchronously.
fn answer(m: Manami, run: Run, call: HostCall) -> BoxFuture<'static, anyhow::Result<String>> {
    Box::pin(async move {
        let core = call.core.clone();
        let out = tokio::task::spawn_blocking(move || {
            let who = asker(&core, call.user_id);
            run(&m, &core, &who, &call.options)
        })
        .await?;
        Ok(out)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::calculator::EvalContext;
    use std::sync::Arc;

    fn o(pairs: &[(&str, &str)]) -> Options {
        pairs.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()
    }

    #[test]
    fn dice_input_from_parts() {
        assert_eq!(dice_input(&o(&[])), "1d6");
        assert_eq!(dice_input(&o(&[("literal", " 2d6 <= 9 ")])), "2d6 <= 9");
        assert_eq!(dice_input(&o(&[("num", "3"), ("dice", "1"), ("operator", ">="), ("operand", "3")])), "3d1 >= 3");
        // The comparison needs both its parts.
        assert_eq!(dice_input(&o(&[("num", "2"), ("operator", ">")])), "2d6");
    }

    #[test]
    fn every_slash_command_is_in_the_help() {
        let help = super::super::help();
        for (usage, _) in USAGES {
            assert!(help.contains(usage), "{usage}");
        }
        assert!(help.chars().count() < 2000);
    }

    fn setup() -> (tempfile::TempDir, Arc<Core>, Manami) {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        )
        .unwrap();
        let m = Manami {
            core: Arc::downgrade(&core),
            vars: Arc::new(EvalContext::new()),
            default_channel: None,
        };
        (dir, core, m)
    }

    /// Calls the slash command as Discord would: the options by name.
    fn call(m: &Manami, core: &Core, name: &str, pairs: &[(&str, &str)]) -> String {
        let run = table().into_iter().find(|e| e.0 == name).unwrap().3;
        run(m, core, &asker(core, "42".into()), &o(pairs))
    }

    #[test]
    fn every_command_is_registered_with_its_options() {
        let t = table();
        let names: Vec<&str> = t.iter().map(|e| e.0).collect();
        assert_eq!(
            names,
            ["ping", "help", "calc", "var", "varbulk", "deletevar", "listvar", "dice", "isprime", "bf"]
        );
        let (_d, core, m) = setup();
        register(&core, &m).unwrap();
        for (_, description, options, _) in &t {
            assert!(description.chars().count() <= 100);
            assert!(options.iter().all(|o| o.description.chars().count() <= 100));
        }
    }

    #[test]
    fn ping_and_help() {
        let (_d, core, m) = setup();
        assert_eq!(call(&m, &core, "ping", &[]), "いるよー！");
        assert!(call(&m, &core, "help", &[]).contains("まなみの自己紹介だよ！"));
    }

    #[test]
    fn calc_and_variables() {
        let (_d, core, m) = setup();
        assert_eq!(call(&m, &core, "calc", &[("expr", "1 + 2 * 3")]), "7");
        // `calc` does not keep `_`.
        assert!(call(&m, &core, "listvar", &[]).contains("変数はないよ！"));
        assert_eq!(call(&m, &core, "var", &[("name", "x"), ("expr", "2 + 3")]), "5");
        assert_eq!(call(&m, &core, "calc", &[("expr", "x * 2")]), "10");
        // The `!` commands see the same variable, and the author is the user id when no name is known.
        assert_eq!(m.run(&core, &Asker { id: "1".into(), name: "n".into() }, "calc", "x + 1").here.unwrap(), "6");
        let list = call(&m, &core, "listvar", &[]);
        assert!(list.starts_with("```\n varname    author\n"));
        assert!(list.contains(" x          42\n"));
        assert!(call(&m, &core, "calc", &[("expr", "zzz")]).ends_with("……だってさ。"));
        assert_eq!(
            call(&m, &core, "deletevar", &[("names", "x y")]),
            "変数 `x` を削除したよ！\n変数 `y` を削除したよ！"
        );
        assert_eq!(call(&m, &core, "deletevar", &[("names", "  ")]), "消去する変数名を指定してね");
        assert!(call(&m, &core, "calc", &[("expr", "x")]).ends_with("……だってさ。"));
        assert_eq!(call(&m, &core, "listvar", &[]), "変数はないよ！");
    }

    #[test]
    fn the_author_is_the_speaker_name() {
        let (_d, core, m) = setup();
        core.db
            .with(|c| {
                // The test Core has core's schema only.
                c.execute_batch(
                    "CREATE TABLE speakers (id INTEGER PRIMARY KEY, platform TEXT, external_id TEXT, name TEXT, created_at INTEGER, last_seen_at INTEGER)",
                )?;
                c.execute(
                    "INSERT INTO speakers(platform, external_id, name, created_at, last_seen_at) VALUES ('discord', '42', 'naot', 0, 0)",
                    [],
                )?;
                Ok(())
            })
            .unwrap();
        call(&m, &core, "var", &[("name", "a"), ("expr", "1")]);
        assert!(call(&m, &core, "listvar", &[]).contains("naot"));
    }

    #[test]
    fn varbulk_takes_many_definitions_and_code_blocks() {
        let (_d, core, m) = setup();
        let out = call(&m, &core, "varbulk", &[("definitions", "a=1; b = a + 1;")]);
        assert_eq!(out, "1\n2");
        let out = call(&m, &core, "varbulk", &[("definitions", "```rs\nc=3; d=c*2\n```")]);
        assert_eq!(out, "3\n6");
        assert_eq!(call(&m, &core, "varbulk", &[("definitions", " ; ")]), "定義する変数がなかったよ");
    }

    #[test]
    fn dice_by_literal_or_parts() {
        let (_d, core, m) = setup();
        assert_eq!(call(&m, &core, "dice", &[("literal", "3d1 >= 3")]), "3D1 -> 3 >= 3 -> OK");
        let parts = [("num", "3"), ("dice", "1"), ("operator", "<"), ("operand", "3")];
        assert_eq!(call(&m, &core, "dice", &parts), "3D1 -> 3 < 3 -> NG");
        assert!(call(&m, &core, "dice", &[]).starts_with("1D6 -> "));
        assert_eq!(call(&m, &core, "dice", &[("literal", "x")]), "しらないコマンドだよ");
        assert_eq!(call(&m, &core, "dice", &[("num", "0")]), "じゃあ振らないよ");
        assert_eq!(call(&m, &core, "dice", &[("num", "1000001")]), "そんないっぱい振れないよ");
    }

    #[test]
    fn isprime_and_bf() {
        let (_d, core, m) = setup();
        assert_eq!(call(&m, &core, "isprime", &[("n", "97")]), "97は素数だよ！");
        assert_eq!(call(&m, &core, "isprime", &[("n", "12")]), "12は素数じゃないよ。素因数は[2, 2, 3]だよ。");
        assert_eq!(call(&m, &core, "isprime", &[("n", "0")]), "0は素数じゃないよ。あたりまえでしょ？");
        assert_eq!(call(&m, &core, "isprime", &[("n", "-3")]), "わかんないよ");
        assert_eq!(call(&m, &core, "bf", &[("code", "++++++++[>+++++++++<-]>.+.")]), "```\nHI\n```");
        assert_eq!(call(&m, &core, "bf", &[("code", ",."), ("input", "A")]), "```\nA\n```");
        assert_eq!(call(&m, &core, "bf", &[("code", "+")]), "出力はなかったよ！");
    }
}
