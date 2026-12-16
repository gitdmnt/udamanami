//! `/channel`: the channel the asker's DMs and `/calcsay` are relayed to, picked from a select menu of the text
//! channels of every server the bot is in (so a DM can pick one too). Over 25 channels, a row of buttons under the
//! menu turns its pages.
//!
//! A menu lives in memory, found by the id in its `custom_id` (`channel:<menu id>:pick` for the menu,
//! `channel:<menu id>:page:<n>` for the buttons). Only the one who ran the command can use it; a choice after a
//! restart finds nothing and is told so.

use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use ioti_core::Core;
use ioti_discord::{
    Button, ButtonPress, ButtonReply, ComponentRow, HostCall, HostChannel, HostCommand, HostGuild,
    Rest, SelectMenu, SelectOption,
};

use super::slash::asker;
use super::{Asker, Manami};

const PREFIX: &str = "channel";
/// Options in one page of the menu: Discord's most.
const PAGE: usize = 25;
/// Characters in an option's label: Discord's most.
const LABEL_MAX: usize = 100;

/// A channel the menu offers.
#[derive(Clone, Debug, PartialEq, Eq)]
struct Entry {
    id: String,
    label: String,
}

/// The text channels of the guilds in the order Discord shows them: servers by name; in a server, the channels
/// outside a category first, then each category's, categories and channels by position.
fn entries(mut guilds: Vec<(HostGuild, Vec<HostChannel>)>) -> Vec<Entry> {
    guilds.sort_by(|(a, _), (b, _)| a.name.cmp(&b.name).then_with(|| a.id.cmp(&b.id)));
    let by_position = |a: &&HostChannel, b: &&HostChannel| {
        a.position.cmp(&b.position).then_with(|| a.id.cmp(&b.id))
    };
    let mut out = Vec::new();
    for (guild, channels) in &guilds {
        let mut categories: Vec<&HostChannel> = (channels.iter())
            .filter(|c| !c.text && channels.iter().any(|t| t.parent_id.as_ref() == Some(&c.id)))
            .collect();
        categories.sort_by(by_position);
        let in_category = |parent: Option<&HostChannel>| {
            let mut list: Vec<&HostChannel> = (channels.iter())
                .filter(|c| c.text && c.parent_id.as_deref() == parent.map(|p| p.id.as_str()))
                .collect();
            list.sort_by(by_position);
            (list.into_iter())
                .map(|c| Entry {
                    id: c.id.clone(),
                    label: label(&match parent {
                        Some(p) => format!("{} / {} / #{}", guild.name, p.name, c.name),
                        None => format!("{} / #{}", guild.name, c.name),
                    }),
                })
                .collect::<Vec<_>>()
        };
        out.extend(in_category(None));
        for category in categories {
            out.extend(in_category(Some(category)));
        }
    }
    out
}

/// The label cut to Discord's length, its end marked.
fn label(text: &str) -> String {
    if text.chars().count() <= LABEL_MAX {
        return text.to_string();
    }
    let mut cut: String = text.chars().take(LABEL_MAX - 1).collect();
    cut.push('…');
    cut
}

/// A menu waiting for its choice.
struct Menu {
    user: String,
    entries: Vec<Entry>,
    /// The relay channel when the menu opened, shown as chosen.
    current: Option<String>,
}

#[derive(Default)]
struct Menus {
    menus: Mutex<HashMap<u64, Menu>>,
    next: AtomicU64,
}

/// The rows of a page of the menu: the menu, and the buttons that turn the pages when there are more than one.
fn rows(id: u64, menu: &Menu, page: usize) -> Vec<ComponentRow> {
    let pages = menu.entries.len().div_ceil(PAGE);
    let page = page.min(pages - 1);
    let options = (menu.entries.iter().skip(page * PAGE).take(PAGE))
        .map(|e| SelectOption {
            label: e.label.clone(),
            value: e.id.clone(),
            default: menu.current.as_ref() == Some(&e.id),
        })
        .collect();
    let placeholder = match pages {
        1 => "代筆先を選んでね".to_string(),
        _ => format!("代筆先を選んでね（{}/{pages}ページ）", page + 1),
    };
    let mut rows = vec![ComponentRow::Select(SelectMenu {
        custom_id: format!("{PREFIX}:{id}:pick"),
        placeholder,
        options,
        disabled: false,
    })];
    if pages > 1 {
        let button = |label: &str, to: usize, disabled: bool| Button {
            custom_id: format!("{PREFIX}:{id}:page:{to}"),
            label: label.into(),
            disabled,
            ..Button::default()
        };
        rows.push(ComponentRow::Buttons(vec![
            button("前へ", page.saturating_sub(1), page == 0),
            button("次へ", page + 1, page + 1 == pages),
        ]));
    }
    rows
}

/// Opens a menu for the user (closing the menus they opened before): its text and its rows, none when there is no
/// channel to pick.
fn open(
    menus: &Menus,
    user: &str,
    now: String,
    current: Option<String>,
    entries: Vec<Entry>,
) -> (String, Vec<ComponentRow>) {
    if entries.is_empty() {
        return (
            format!("{now}\n選べるテキストチャンネルがないよ"),
            Vec::new(),
        );
    }
    let id = menus.next.fetch_add(1, Ordering::SeqCst);
    let menu = Menu {
        user: user.into(),
        entries,
        current,
    };
    let rows = rows(id, &menu, 0);
    let mut all = menus.menus.lock().unwrap();
    all.retain(|_, m| m.user != user);
    all.insert(id, menu);
    (now, rows)
}

/// A choice in the menu or a press of its buttons. A choice sets the relay channel and takes the menu away.
fn press(
    menus: &Menus,
    m: &Manami,
    core: &Core,
    user: &str,
    custom_id: &str,
    values: &[String],
) -> ButtonReply {
    let mut parts = custom_id.split(':').skip(1);
    let Some(id) = parts.next().and_then(|s| s.parse::<u64>().ok()) else {
        return ButtonReply::Ignore;
    };
    let mut all = menus.menus.lock().unwrap();
    let Some(menu) = all.get(&id) else {
        return ButtonReply::Private(
            "このメニューはもう使えないよ。もう一回 /channel で開いてね".into(),
        );
    };
    if menu.user != user {
        return ButtonReply::Private("このメニューは /channel を使った人だけが操作できるよ".into());
    }
    match (
        parts.next(),
        parts.next().and_then(|s| s.parse::<usize>().ok()),
    ) {
        (Some("page"), Some(page)) => ButtonReply::UpdateRows {
            text: None,
            rows: Some(rows(id, menu, page)),
        },
        (Some("pick"), _) => {
            let Some(channel) = values
                .first()
                .filter(|v| menu.entries.iter().any(|e| &e.id == *v))
            else {
                return ButtonReply::Private("そのチャンネルは選べないよ".into());
            };
            all.remove(&id);
            drop(all);
            let who = Asker {
                id: user.into(),
                name: String::new(),
            };
            ButtonReply::UpdateRows {
                text: Some(m.channel(core, &who, channel)),
                rows: Some(Vec::new()),
            }
        }
        _ => ButtonReply::Ignore,
    }
}

/// The text channels of every server the bot is in. A server whose channels cannot be read is left out.
async fn list(rest: &Rest) -> anyhow::Result<Vec<Entry>> {
    let guilds = rest.guilds().await?;
    let lists = futures::future::join_all(guilds.iter().map(|g| rest.channels(&g.id))).await;
    let mut out = Vec::new();
    for (guild, channels) in guilds.into_iter().zip(lists) {
        match channels {
            Ok(c) => out.push((guild, c)),
            Err(e) => tracing::warn!("channels of guild {}: {e:#}", guild.id),
        }
    }
    Ok(entries(out))
}

pub(super) fn register(core: &Core, m: &Manami) -> anyhow::Result<()> {
    let menus = Arc::new(Menus::default());
    let (mm, mn) = (m.clone(), menus.clone());
    ioti_discord::add_button_handler(
        core,
        PREFIX,
        Arc::new(move |p: ButtonPress| {
            let (m, menus) = (mm.clone(), mn.clone());
            Box::pin(async move {
                let reply = tokio::task::spawn_blocking(move || {
                    press(&menus, &m, &p.core, &p.user_id, &p.custom_id, &p.values)
                })
                .await?;
                Ok(reply)
            })
        }),
    );
    let m = m.clone();
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "channel".into(),
            description: "代筆先のチャンネルを選ぶよ！".into(),
            options: Vec::new(),
            run: Arc::new(move |call: HostCall| {
                let (m, menus) = (m.clone(), menus.clone());
                Box::pin(async move {
                    let entries = match list(&call.rest).await {
                        Ok(e) => e,
                        Err(e) => {
                            tracing::warn!("/channel: {e:#}");
                            return Ok(
                                "チャンネルの一覧を取れなかったよ……もう一回試してみて".into()
                            );
                        }
                    };
                    let (core, user) = (call.core.clone(), call.user_id.clone());
                    let (now, current) = tokio::task::spawn_blocking(move || {
                        let who = asker(&core, user);
                        (m.channel(&core, &who, ""), m.room(&core, &who))
                    })
                    .await?;
                    let (text, rows) = open(&menus, &call.user_id, now, current, entries);
                    call.set_components(&rows)?;
                    Ok(text)
                })
            }),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::super::Asker;
    use super::super::tests::{core, manami};
    use super::*;

    fn guild(id: &str, name: &str) -> HostGuild {
        HostGuild {
            id: id.into(),
            name: name.into(),
        }
    }

    fn ch(id: &str, name: &str, text: bool, position: i32, parent: Option<&str>) -> HostChannel {
        HostChannel {
            id: id.into(),
            name: name.into(),
            text,
            position,
            parent_id: parent.map(Into::into),
        }
    }

    fn numbered(n: usize) -> Vec<Entry> {
        (1..=n)
            .map(|i| Entry {
                id: i.to_string(),
                label: format!("#{i}"),
            })
            .collect()
    }

    fn menu(user: &str, n: usize) -> Menu {
        Menu {
            user: user.into(),
            entries: numbered(n),
            current: None,
        }
    }

    fn select(row: &ComponentRow) -> &SelectMenu {
        match row {
            ComponentRow::Select(s) => s,
            other => panic!("not a menu: {other:?}"),
        }
    }

    fn buttons(row: &ComponentRow) -> &[Button] {
        match row {
            ComponentRow::Buttons(b) => b,
            other => panic!("not buttons: {other:?}"),
        }
    }

    #[test]
    fn the_channel_is_set_and_told() {
        let (_d, core) = core();
        let m = manami(&core);
        let who = Asker {
            id: "42".into(),
            name: "naot".into(),
        };
        // None given: the present one (the default until one is set).
        assert_eq!(m.channel(&core, &who, ""), "今は<#100>で代筆してるよ");
        assert_eq!(m.channel(&core, &who, "200"), "送信先を<#200>に設定したよ");
        assert_eq!(m.channel(&core, &who, ""), "今は<#200>で代筆してるよ");
        // Another person keeps the default.
        let other = Asker {
            id: "7".into(),
            name: "x".into(),
        };
        assert_eq!(m.channel(&core, &other, ""), "今は<#100>で代筆してるよ");
    }

    #[test]
    fn channels_come_in_discords_order_text_only() {
        let guilds = vec![
            (guild("2", "べつ"), vec![ch("20", "general", true, 0, None)]),
            (
                guild("1", "あそび"),
                vec![
                    ch("15", "雑談", true, 1, Some("12")),
                    ch("11", "voice", false, 0, None),
                    ch("12", "話す", false, 2, None),
                    ch("13", "お知らせ", true, 5, None),
                    ch("14", "ルール", true, 0, Some("12")),
                    ch("16", "空", false, 1, None),
                    ch("17", "上", true, 0, Some("18")),
                    ch("18", "前", false, 1, None),
                ],
            ),
        ];
        let got: Vec<(String, String)> = entries(guilds)
            .into_iter()
            .map(|e| (e.id, e.label))
            .collect();
        let want = [
            ("13", "あそび / #お知らせ"),
            ("17", "あそび / 前 / #上"),
            ("14", "あそび / 話す / #ルール"),
            ("15", "あそび / 話す / #雑談"),
            ("20", "べつ / #general"),
        ];
        assert_eq!(got, want.map(|(i, l)| (i.to_string(), l.to_string())));
    }

    #[test]
    fn long_labels_are_cut_to_discords_length() {
        let long = "あ".repeat(120);
        let got = entries(vec![(guild("1", &long), vec![ch("2", "x", true, 0, None)])]);
        assert_eq!(got[0].label.chars().count(), LABEL_MAX);
        assert!(got[0].label.ends_with('…'));
        assert_eq!(label("短い"), "短い");
    }

    #[test]
    fn up_to_25_channels_have_no_page_buttons() {
        let rows = rows(7, &menu("42", 25), 0);
        assert_eq!(rows.len(), 1);
        let s = select(&rows[0]);
        assert_eq!(s.options.len(), 25);
        assert_eq!(s.custom_id, "channel:7:pick");
    }

    #[test]
    fn over_25_channels_turn_pages_under_the_menu() {
        let m = menu("42", 30);
        let first = rows(7, &m, 0);
        assert_eq!(first.len(), 2);
        assert_eq!(select(&first[0]).options.len(), 25);
        assert_eq!(
            select(&first[0]).placeholder,
            "代筆先を選んでね（1/2ページ）"
        );
        let b = buttons(&first[1]);
        assert_eq!(
            (b[0].custom_id.as_str(), b[0].disabled),
            ("channel:7:page:0", true)
        );
        assert_eq!(
            (b[1].custom_id.as_str(), b[1].disabled),
            ("channel:7:page:1", false)
        );
        let second = rows(7, &m, 1);
        let s = select(&second[0]);
        assert_eq!(s.options.len(), 5);
        assert_eq!(s.options[0].value, "26");
        let b = buttons(&second[1]);
        assert_eq!(
            (b[0].custom_id.as_str(), b[0].disabled),
            ("channel:7:page:0", false)
        );
        assert!(b[1].disabled);
    }

    #[test]
    fn a_page_button_shows_its_page_and_the_current_one_is_chosen() {
        let (_d, core) = core();
        let m = manami(&core);
        let menus = Menus::default();
        let (text, rows) = open(
            &menus,
            "42",
            "今は<#100>で代筆してるよ".into(),
            Some("27".into()),
            numbered(30),
        );
        assert_eq!(text, "今は<#100>で代筆してるよ");
        assert_eq!(rows.len(), 2);
        let ButtonReply::UpdateRows {
            text: None,
            rows: Some(rows),
        } = press(&menus, &m, &core, "42", "channel:0:page:1", &[])
        else {
            panic!("not a page");
        };
        let s = select(&rows[0]);
        assert_eq!(s.options[0].value, "26");
        assert!(s.options.iter().any(|o| o.value == "27" && o.default));
    }

    #[test]
    fn a_choice_sets_the_relay_channel_and_takes_the_menu_away() {
        let (_d, core) = core();
        let m = manami(&core);
        let menus = Menus::default();
        open(&menus, "42", String::new(), None, numbered(3));
        let reply = press(&menus, &m, &core, "42", "channel:0:pick", &["2".into()]);
        assert_eq!(
            reply,
            ButtonReply::UpdateRows {
                text: Some("送信先を<#2>に設定したよ".into()),
                rows: Some(Vec::new())
            }
        );
        let who = Asker {
            id: "42".into(),
            name: String::new(),
        };
        assert_eq!(m.room(&core, &who).as_deref(), Some("2"));
        // The menu is gone.
        let again = press(&menus, &m, &core, "42", "channel:0:pick", &["3".into()]);
        assert_eq!(
            again,
            ButtonReply::Private(
                "このメニューはもう使えないよ。もう一回 /channel で開いてね".into()
            )
        );
        assert_eq!(m.room(&core, &who).as_deref(), Some("2"));
    }

    #[test]
    fn someone_else_cannot_use_the_menu() {
        let (_d, core) = core();
        let m = manami(&core);
        let menus = Menus::default();
        open(&menus, "42", String::new(), None, numbered(30));
        let refused =
            ButtonReply::Private("このメニューは /channel を使った人だけが操作できるよ".into());
        assert_eq!(
            press(&menus, &m, &core, "7", "channel:0:pick", &["2".into()]),
            refused
        );
        assert_eq!(
            press(&menus, &m, &core, "7", "channel:0:page:1", &[]),
            refused
        );
        let (who, other) = (
            Asker {
                id: "42".into(),
                name: String::new(),
            },
            Asker {
                id: "7".into(),
                name: String::new(),
            },
        );
        assert_eq!(m.room(&core, &other).as_deref(), Some("100"));
        assert_eq!(m.room(&core, &who).as_deref(), Some("100"));
        // The menu is still the asker's.
        assert!(matches!(
            press(&menus, &m, &core, "42", "channel:0:pick", &["2".into()]),
            ButtonReply::UpdateRows { .. }
        ));
    }

    #[test]
    fn a_channel_not_offered_is_refused_and_none_leaves_no_menu() {
        let (_d, core) = core();
        let m = manami(&core);
        let menus = Menus::default();
        open(&menus, "42", String::new(), None, numbered(3));
        let reply = press(&menus, &m, &core, "42", "channel:0:pick", &["999".into()]);
        assert_eq!(
            reply,
            ButtonReply::Private("そのチャンネルは選べないよ".into())
        );
        let (text, rows) = open(
            &menus,
            "42",
            "代筆先はまだ決まってないよ".into(),
            None,
            Vec::new(),
        );
        assert_eq!(
            text,
            "代筆先はまだ決まってないよ\n選べるテキストチャンネルがないよ"
        );
        assert!(rows.is_empty());
    }

    #[test]
    fn the_three_commands_register_beside_the_others() {
        let (_d, core) = core();
        let m = manami(&core);
        super::super::slash::register(&core, &m).unwrap();
        super::super::calcsay::register(&core, &m).unwrap();
        super::register(&core, &m).unwrap();
        super::super::cclemon::register(&core).unwrap();
    }
}
