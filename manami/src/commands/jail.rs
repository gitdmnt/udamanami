//! `/jail <user> [term]` (旧 `jail.rs`): the two jail roles go on, and a task takes them off after the term.
//!
//! The roles are the env vars `JAIL_MARK_ROLE_ID` and `JAIL_MAIN_ROLE_ID`, as before. Who is jailed is kept in the
//! setting `KEY` (the old bot kept it in memory only). The old bot freed everyone at each start; so does this one,
//! once the bot is online (`amnesty`), for those the table knows: a restart would lose the timers otherwise, and
//! ioti-discord's `Rest` cannot list the members, so someone given the roles by hand is not found.

use std::collections::BTreeMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use futures::future::BoxFuture;
use ioti_core::{Core, CoreEvent};
use ioti_discord::{HostCommand, HostOption, OptionKind, Rest};
use serde::{Deserialize, Serialize};

use super::unjail::release;
use super::{edit, stored};

pub(super) const KEY: &str = "manami_jail";
pub(super) const NO_ROLES: &str = "収監用のロールが設定されてないよ";
const TERM_DEFAULT: u64 = 15;
const TERM_MAX: i64 = 3600;

#[derive(Clone, Debug, PartialEq)]
pub(super) struct Roles {
    pub mark: String,
    pub main: String,
}

impl Roles {
    pub(super) fn from_env() -> Option<Self> {
        let get = |k: &str| std::env::var(k).ok().map(|v| v.trim().to_string()).filter(|v| !v.is_empty() && v != "0");
        Some(Self { mark: get("JAIL_MARK_ROLE_ID")?, main: get("JAIL_MAIN_ROLE_ID")? })
    }
}

/// A jailed user. `id` tells one sentence from the next: only its own release counts.
#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub(super) struct Entry {
    pub guild: String,
    pub id: u64,
    pub end_ms: i64,
}

/// What the commands need of Discord (`Rest`; a fake in the tests).
pub(super) trait Discord: Send + Sync + 'static {
    fn grant<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn revoke<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn say<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
}

impl Discord for Rest {
    fn grant<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(self.add_role(guild, user, role))
    }
    fn revoke<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(self.remove_role(guild, user, role))
    }
    fn say<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(async move { self.send(channel, text).await.map(|_| ()) })
    }
}

static NEXT_ID: AtomicU64 = AtomicU64::new(1);

fn now_ms() -> i64 {
    SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |d| d.as_millis() as i64)
}

fn secs_left(end_ms: i64, now_ms: i64) -> i64 {
    (end_ms - now_ms).max(0) / 1000
}

/// Puts the roles on `user` and records the sentence. Returns the answer, and the id of the sentence when its
/// release is to be scheduled.
pub(super) async fn jail<D: Discord>(
    d: &D,
    core: &Core,
    roles: &Roles,
    guild: &str,
    user: &str,
    term: Duration,
    now_ms: i64,
) -> (String, Option<u64>) {
    for role in [&roles.mark, &roles.main] {
        if d.grant(guild, user, role).await.is_err() {
            return ("収監に失敗したよ".to_owned(), None);
        }
    }
    let mention = format!("<@{user}>");
    let secs = term.as_secs();
    let end_ms = now_ms + term.as_millis() as i64;
    let answer = match stored::<Entry>(core, KEY).remove(user) {
        Some(old) if old.end_ms > end_ms => {
            let left = secs_left(old.end_ms, now_ms);
            return (format!("{mention}はすでに収監中だよ（残り刑期：{left}秒）"), None);
        }
        Some(old) => {
            let left = secs_left(old.end_ms, now_ms);
            format!("{mention}を再収監したよ（残り刑期：{left}秒 → {secs}秒）")
        }
        None => format!("{mention}を収監したよ（刑期：{secs}秒）"),
    };
    let id = NEXT_ID.fetch_add(1, Ordering::Relaxed);
    let entry = Entry { guild: guild.to_string(), id, end_ms };
    if let Err(e) = edit::<Entry>(core, KEY, |m| {
        m.insert(user.to_string(), entry);
    }) {
        tracing::warn!("jail table: {e:#}");
        return ("再収監に失敗したよ".to_owned(), None);
    }
    (answer, Some(id))
}

/// Frees everyone in the table when the bot first comes online, and says so in `debug_channel`.
fn amnesty(core: &Arc<Core>, roles: Roles, debug_channel: Option<String>) {
    let mut rx = core.events.subscribe();
    let weak = Arc::downgrade(core);
    core.spawn(async move {
        while let Ok(ev) = rx.recv().await {
            let CoreEvent::DiscordChanged { bot_id } = ev else { continue };
            let Some(core) = weak.upgrade() else { break };
            if ioti_discord::status(&core, bot_id).state != "online" {
                continue;
            }
            let rest = ioti_discord::rest(&core, bot_id);
            let users: BTreeMap<String, Entry> = stored(&core, KEY);
            for user in users.keys() {
                let said = release(&rest, &core, &roles, user, None).await;
                if let (Some(text), Some(ch)) = (said, &debug_channel) {
                    let _ = rest.say(ch, &text).await;
                }
            }
            break;
        }
    });
}

pub(super) fn register(core: &Arc<Core>, debug_channel: Option<String>) -> anyhow::Result<()> {
    let roles = Roles::from_env();
    match &roles {
        Some(r) => amnesty(core, r.clone(), debug_channel),
        None => tracing::warn!("JAIL_MARK_ROLE_ID or JAIL_MAIN_ROLE_ID is not set: /jail does nothing"),
    }
    super::unjail::register(core, roles.clone())?;
    let option = |name: &str, description: &str, required: bool, kind, max: Option<i64>| HostOption {
        name: name.into(),
        description: description.into(),
        required,
        kind,
        min: max.map(|_| 0),
        max,
        ..Default::default()
    };
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "jail".into(),
            description: "指定した人を指定した時間だけ収監するよ".into(),
            options: vec![
                option("user", "収監する人", true, OptionKind::User, None),
                option("term", "刑期（秒）", false, OptionKind::Integer, Some(TERM_MAX)),
            ],
            run: Arc::new(move |call| {
                let roles = roles.clone();
                Box::pin(async move {
                    let Some(roles) = roles else { return Ok(NO_ROLES.to_owned()) };
                    let (Some(user), Some(guild)) = (call.options.get("user"), call.guild_id.as_ref()) else {
                        return Ok("サーバーの中で、誰かを指定して使ってね".to_owned());
                    };
                    let term = Duration::from_secs(call.integer("term").map_or(TERM_DEFAULT, |t| t.clamp(0, TERM_MAX) as u64));
                    let (answer, id) = jail(&call.rest, &call.core, &roles, guild, user, term, now_ms()).await;
                    if let Some(id) = id {
                        let (rest, core, user, channel) =
                            (call.rest.clone(), call.core.clone(), user.clone(), call.channel_id.clone());
                        call.core.spawn(async move {
                            tokio::time::sleep(term).await;
                            if let Some(text) = release(&rest, &core, &roles, &user, Some(id)).await {
                                let _ = rest.say(&channel, &text).await;
                            }
                        });
                    }
                    Ok(answer)
                })
            }),
        },
    )
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;
    use std::sync::Mutex;

    #[derive(Default)]
    pub struct Fake {
        pub log: Mutex<Vec<String>>,
        pub fail: bool,
    }

    impl Fake {
        fn act(&self, what: &str, args: [&str; 3]) -> anyhow::Result<()> {
            anyhow::ensure!(!self.fail, "refused");
            self.log.lock().unwrap().push(format!("{what} {} {} {}", args[0], args[1], args[2]));
            Ok(())
        }
    }

    impl Discord for Fake {
        fn grant<'a>(&'a self, g: &'a str, u: &'a str, r: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move { self.act("grant", [g, u, r]) })
        }
        fn revoke<'a>(&'a self, g: &'a str, u: &'a str, r: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move { self.act("revoke", [g, u, r]) })
        }
        fn say<'a>(&'a self, c: &'a str, t: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move { self.act("say", [c, t, ""]) })
        }
    }

    pub fn core() -> (tempfile::TempDir, Arc<Core>) {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        )
        .unwrap();
        (dir, core)
    }

    fn roles() -> Roles {
        Roles { mark: "10".into(), main: "20".into() }
    }

    const T: Duration = Duration::from_secs(60);

    #[tokio::test]
    async fn jails_with_both_roles_and_records_the_sentence() {
        let (_d, core) = core();
        let fake = Fake::default();
        let (answer, id) = jail(&fake, &core, &roles(), "g", "5", T, 0).await;
        assert_eq!(answer, "<@5>を収監したよ（刑期：60秒）");
        assert!(id.is_some());
        assert_eq!(*fake.log.lock().unwrap(), ["grant g 5 10", "grant g 5 20"]);
        let e = &stored::<Entry>(&core, KEY)["5"];
        assert_eq!((e.guild.as_str(), e.id, e.end_ms), ("g", id.unwrap(), 60_000));
    }

    #[tokio::test]
    async fn a_shorter_sentence_on_a_jailed_user_is_refused_and_a_longer_one_replaces_it() {
        let (_d, core) = core();
        let fake = Fake::default();
        let (_, first) = jail(&fake, &core, &roles(), "g", "5", T, 0).await;
        let (answer, id) = jail(&fake, &core, &roles(), "g", "5", Duration::from_secs(10), 20_000).await;
        assert_eq!(answer, "<@5>はすでに収監中だよ（残り刑期：40秒）");
        assert_eq!(id, None);
        assert_eq!(stored::<Entry>(&core, KEY)["5"].id, first.unwrap());
        let (answer, id) = jail(&fake, &core, &roles(), "g", "5", Duration::from_secs(100), 20_000).await;
        assert_eq!(answer, "<@5>を再収監したよ（残り刑期：40秒 → 100秒）");
        assert_ne!(id.unwrap(), first.unwrap());
        // The first sentence's release no longer counts.
        assert_eq!(release(&fake, &core, &roles(), "5", first).await, None);
        assert!(release(&fake, &core, &roles(), "5", id).await.is_some());
    }

    #[tokio::test]
    async fn a_refusal_of_discord_jails_nobody() {
        let (_d, core) = core();
        let fake = Fake { fail: true, ..Default::default() };
        let (answer, id) = jail(&fake, &core, &roles(), "g", "5", T, 0).await;
        assert_eq!((answer.as_str(), id), ("収監に失敗したよ", None));
        assert!(stored::<Entry>(&core, KEY).is_empty());
    }

    #[test]
    fn the_command_is_registered_with_its_options() {
        let (_d, core) = core();
        register(&core, None).unwrap();
    }
}
