//! `/jail <user> [term]` (旧 `jail.rs`): the two jail roles go on, and a task takes them off after the term.
//!
//! The roles are the env vars `JAIL_MARK_ROLE_ID` and `JAIL_MAIN_ROLE_ID`, as before. The table in the setting `KEY`
//! only keeps each sentence's id and end, so that a later `/jail` replaces the release of an earlier one (the old bot
//! kept it in memory). Who is jailed is whoever has one of the roles, as before: the old bot freed everyone who had
//! them at each start, and so does this one (`amnesty`, once the bot is online), found by listing the members of the
//! servers in the bot's `guilds` (`Rest::members`; the Server Members Intent must be on). Someone given the roles by
//! hand is freed too, and the table is emptied at that point because the timers are gone.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use futures::future::BoxFuture;
use ioti_core::{Core, CoreEvent};
use ioti_discord::{HostCommand, HostMember, HostOption, OptionKind, Rest};
use serde::{Deserialize, Serialize};

use super::unjail::{free_all, release};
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
    pub id: u64,
    pub end_ms: i64,
}

/// What the commands need of Discord (`Rest`; a fake in the tests).
pub(super) trait Discord: Send + Sync + 'static {
    fn grant<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn revoke<'a>(&'a self, guild: &'a str, user: &'a str, role: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn say<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    /// One page of the members, as `Rest::members`.
    fn members<'a>(
        &'a self,
        guild: &'a str,
        limit: u16,
        after: Option<&'a str>,
    ) -> BoxFuture<'a, anyhow::Result<Vec<HostMember>>>;
    fn member<'a>(&'a self, guild: &'a str, user: &'a str) -> BoxFuture<'a, anyhow::Result<HostMember>>;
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
    fn members<'a>(
        &'a self,
        guild: &'a str,
        limit: u16,
        after: Option<&'a str>,
    ) -> BoxFuture<'a, anyhow::Result<Vec<HostMember>>> {
        Box::pin(Rest::members(self, guild, limit, after))
    }
    fn member<'a>(&'a self, guild: &'a str, user: &'a str) -> BoxFuture<'a, anyhow::Result<HostMember>> {
        Box::pin(Rest::member(self, guild, user))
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
    let entry = Entry { id, end_ms };
    if let Err(e) = edit::<Entry>(core, KEY, |m| {
        m.insert(user.to_string(), entry);
    }) {
        tracing::warn!("jail table: {e:#}");
        return ("再収監に失敗したよ".to_owned(), None);
    }
    (answer, Some(id))
}

/// Frees everyone who has a jail role in each server of the bot when it first comes online, and says so in
/// `debug_channel`. A server whose members cannot be listed is reported there and skipped; the start goes on.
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
            for guild in ioti_discord::config(&core, bot_id).guilds {
                let said = free_all(&rest, &core, &roles, &guild).await;
                if let Some(ch) = &debug_channel {
                    for text in said {
                        let _ = rest.say(ch, &text).await;
                    }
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
                        let (rest, core, guild, user, channel) = (
                            call.rest.clone(),
                            call.core.clone(),
                            guild.clone(),
                            user.clone(),
                            call.channel_id.clone(),
                        );
                        call.core.spawn(async move {
                            tokio::time::sleep(term).await;
                            if let Some(text) = release(&rest, &core, &roles, &guild, &user, id).await {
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

    /// `members` is every member of the fake server in order of id; `members_fail` is a server where the Server
    /// Members Intent is off.
    #[derive(Default)]
    pub struct Fake {
        pub log: Mutex<Vec<String>>,
        pub fail: bool,
        pub members: Vec<HostMember>,
        pub members_fail: bool,
    }

    impl Fake {
        fn act(&self, what: &str, args: [&str; 3]) -> anyhow::Result<()> {
            anyhow::ensure!(!self.fail, "refused");
            self.log.lock().unwrap().push(format!("{what} {} {} {}", args[0], args[1], args[2]));
            Ok(())
        }

        /// A member with the roles `roles`, id `id`.
        pub fn member(id: u64, roles: &[&str]) -> HostMember {
            HostMember {
                user_id: id.to_string(),
                name: format!("m{id}"),
                is_bot: false,
                roles: roles.iter().map(|r| r.to_string()).collect(),
            }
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
        fn members<'a>(
            &'a self,
            g: &'a str,
            limit: u16,
            after: Option<&'a str>,
        ) -> BoxFuture<'a, anyhow::Result<Vec<HostMember>>> {
            Box::pin(async move {
                anyhow::ensure!(!self.members_fail, "Missing Access");
                self.log.lock().unwrap().push(format!("members {g} {limit} {}", after.unwrap_or("-")));
                let after = after.map_or(0, |a| a.parse::<u64>().unwrap());
                let page = self.members.iter().filter(|m| m.user_id.parse::<u64>().unwrap() > after);
                Ok(page.take(limit as usize).cloned().collect())
            })
        }
        fn member<'a>(&'a self, _g: &'a str, u: &'a str) -> BoxFuture<'a, anyhow::Result<HostMember>> {
            Box::pin(async move {
                self.members.iter().find(|m| m.user_id == u).cloned().ok_or_else(|| anyhow::anyhow!("Unknown Member"))
            })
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
        assert_eq!((e.id, e.end_ms), (id.unwrap(), 60_000));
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
        let fake = Fake { members: vec![Fake::member(5, &["10", "20"])], ..Default::default() };
        assert_eq!(release(&fake, &core, &roles(), "g", "5", first.unwrap()).await, None);
        assert!(release(&fake, &core, &roles(), "g", "5", id.unwrap()).await.is_some());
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
