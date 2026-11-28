//! `/unjail <user>`, the release `/jail` schedules, and the amnesty (旧 `unjail.rs`). Who is jailed is whoever has a
//! jail role, as in the old bot, not whoever the table of `jail` knows: the roles come off even when someone gave
//! them by hand. The members are listed with `Rest::members` (all pages), which needs the Server Members Intent;
//! without it the answer says so, and nothing else is affected.

use ioti_core::Core;
use ioti_discord::{HostCommand, HostMember, HostOption, OptionKind};

use super::jail::{Discord, Entry, Roles, KEY};
use super::{edit, stored};

/// Members asked for in one page; the most Discord gives.
const PAGE: u16 = 1000;

pub(super) const MEMBERS_FAILED: &str = "メンバーの一覧を取れなかったよ（Bot の Server Members Intent が有効か確認してね）";

fn has_role(m: &HostMember, roles: &Roles) -> bool {
    m.roles.iter().any(|r| *r == roles.mark || *r == roles.main)
}

/// The ids of everyone in `guild` with a jail role, from all pages of the member list.
async fn holders<D: Discord>(d: &D, guild: &str, roles: &Roles) -> anyhow::Result<Vec<String>> {
    let mut found = Vec::new();
    let mut after: Option<String> = None;
    loop {
        let page = d.members(guild, PAGE, after.as_deref()).await?;
        found.extend(page.iter().filter(|m| has_role(m, roles)).map(|m| m.user_id.clone()));
        match page.last() {
            Some(last) if page.len() >= PAGE as usize => after = Some(last.user_id.clone()),
            _ => return Ok(found),
        }
    }
}

/// Takes both roles off `user`. What to tell the channel.
async fn strip<D: Discord>(d: &D, roles: &Roles, guild: &str, user: &str) -> String {
    for role in [&roles.mark, &roles.main] {
        if d.revoke(guild, user, role).await.is_err() {
            return "釈放に失敗したよ".to_owned();
        }
    }
    format!("<@{user}>を釈放したよ")
}

/// Forgets the sentence of `user`; false when it is not the sentence `id` (a later `/jail` replaced it).
fn forget(core: &Core, user: &str, id: Option<u64>) -> bool {
    let Some(entry) = stored::<Entry>(core, KEY).remove(user) else { return true };
    if id.is_some_and(|id| id != entry.id) {
        return false;
    }
    if let Err(e) = edit::<Entry>(core, KEY, |m| {
        m.remove(user);
    }) {
        tracing::warn!("jail table: {e:#}");
    }
    true
}

/// The release a `/jail` scheduled, for the sentence `id`. Returns what to tell the channel, None when nothing was
/// done (a later sentence, or the roles are already off).
pub(super) async fn release<D: Discord>(
    d: &D,
    core: &Core,
    roles: &Roles,
    guild: &str,
    user: &str,
    id: u64,
) -> Option<String> {
    if !forget(core, user, Some(id)) {
        return None;
    }
    match d.member(guild, user).await {
        Ok(m) if !has_role(&m, roles) => None,
        Ok(_) => Some(strip(d, roles, guild, user).await),
        Err(e) => {
            tracing::warn!("jail release: {e:#}");
            Some("釈放に失敗したよ".to_owned())
        }
    }
}

/// `/unjail`: frees `user` if he has a jail role.
pub(super) async fn unjail<D: Discord>(d: &D, core: &Core, roles: &Roles, guild: &str, user: &str) -> String {
    forget(core, user, None);
    match holders(d, guild, roles).await {
        Err(e) => {
            tracing::warn!("unjail: {e:#}");
            MEMBERS_FAILED.to_owned()
        }
        Ok(found) if found.iter().any(|u| u == user) => strip(d, roles, guild, user).await,
        Ok(_) => "その人は収監されてないよ".to_owned(),
    }
}

/// The amnesty of a server: frees everyone with a jail role and empties the table. Returns what to tell the debug
/// channel.
pub(super) async fn free_all<D: Discord>(d: &D, core: &Core, roles: &Roles, guild: &str) -> Vec<String> {
    if let Err(e) = edit::<Entry>(core, KEY, |m| m.clear()) {
        tracing::warn!("jail table: {e:#}");
    }
    match holders(d, guild, roles).await {
        Err(e) => {
            tracing::warn!("amnesty in {guild}: {e:#}");
            vec![format!("{guild} の恩赦はできなかったよ。{MEMBERS_FAILED}")]
        }
        Ok(found) => {
            let mut said = Vec::new();
            for user in found {
                said.push(strip(d, roles, guild, &user).await);
            }
            said
        }
    }
}

pub(super) fn register(core: &Core, roles: Option<Roles>) -> anyhow::Result<()> {
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "unjail".into(),
            description: "収監を解除するよ！".into(),
            options: vec![HostOption {
                name: "user".into(),
                description: "釈放する人".into(),
                required: true,
                kind: OptionKind::User,
                ..Default::default()
            }],
            run: std::sync::Arc::new(move |call| {
                let roles = roles.clone();
                Box::pin(async move {
                    let Some(roles) = roles else {
                        return Ok(super::jail::NO_ROLES.to_owned());
                    };
                    let (Some(user), Some(guild)) = (call.options.get("user"), call.guild_id.as_ref()) else {
                        return Ok("サーバーの中で、誰かを指定して使ってね".to_owned());
                    };
                    Ok(unjail(&call.rest, &call.core, &roles, guild, user).await)
                })
            }),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::super::jail::tests::{core, Fake};
    use super::*;

    fn roles() -> Roles {
        Roles { mark: "10".into(), main: "20".into() }
    }

    fn put(core: &Core, user: &str, id: u64) {
        edit::<Entry>(core, KEY, |m| {
            m.insert(user.into(), Entry { id, end_ms: 0 });
        })
        .unwrap();
    }

    /// 2300 members over three pages; 7, 1500 and 2300 have the roles (one of them has only one), 8 has another role.
    fn big() -> Fake {
        let members = (1..=2300u64)
            .map(|i| match i {
                7 => Fake::member(i, &["10", "20"]),
                1500 => Fake::member(i, &["20"]),
                2300 => Fake::member(i, &["10"]),
                8 => Fake::member(i, &["99"]),
                _ => Fake::member(i, &[]),
            })
            .collect();
        Fake { members, ..Default::default() }
    }

    fn revoked(fake: &Fake) -> Vec<String> {
        fake.log.lock().unwrap().iter().filter(|l| l.starts_with("revoke")).cloned().collect()
    }

    #[tokio::test]
    async fn the_amnesty_frees_every_holder_across_pages_and_empties_the_table() {
        let (_d, core) = core();
        put(&core, "5", 1);
        let fake = big();
        let said = free_all(&fake, &core, &roles(), "g").await;
        assert_eq!(said, ["<@7>を釈放したよ", "<@1500>を釈放したよ", "<@2300>を釈放したよ"]);
        assert_eq!(
            revoked(&fake),
            ["revoke g 7 10", "revoke g 7 20", "revoke g 1500 10", "revoke g 1500 20", "revoke g 2300 10", "revoke g 2300 20"]
        );
        let pages: Vec<_> = fake.log.lock().unwrap().iter().filter(|l| l.starts_with("members")).cloned().collect();
        assert_eq!(pages, ["members g 1000 -", "members g 1000 1000", "members g 1000 2000"]);
        assert!(stored::<Entry>(&core, KEY).is_empty());
    }

    #[tokio::test]
    async fn a_page_of_exactly_the_limit_is_followed_by_an_empty_one() {
        let (_d, core) = core();
        let fake = Fake { members: (1..=1000).map(|i| Fake::member(i, &["10"])).collect(), ..Default::default() };
        assert_eq!(free_all(&fake, &core, &roles(), "g").await.len(), 1000);
        let pages = fake.log.lock().unwrap().iter().filter(|l| l.starts_with("members")).count();
        assert_eq!(pages, 2);
    }

    #[tokio::test]
    async fn unjail_frees_a_user_who_got_the_roles_by_hand() {
        let (_d, core) = core();
        let fake = big();
        // 2300 is on the third page, and nobody put him in the table.
        assert_eq!(unjail(&fake, &core, &roles(), "g", "2300").await, "<@2300>を釈放したよ");
        assert_eq!(revoked(&fake), ["revoke g 2300 10", "revoke g 2300 20"]);
    }

    #[tokio::test]
    async fn unjail_leaves_a_user_without_the_roles_and_forgets_his_sentence() {
        let (_d, core) = core();
        put(&core, "8", 1);
        let fake = big();
        assert_eq!(unjail(&fake, &core, &roles(), "g", "8").await, "その人は収監されてないよ");
        assert!(revoked(&fake).is_empty());
        assert!(stored::<Entry>(&core, KEY).is_empty());
    }

    #[tokio::test]
    async fn without_the_members_intent_unjail_says_so_and_the_amnesty_goes_on() {
        let (_d, core) = core();
        let fake = Fake { members_fail: true, ..big() };
        assert_eq!(unjail(&fake, &core, &roles(), "g", "7").await, MEMBERS_FAILED);
        let said = free_all(&fake, &core, &roles(), "g").await;
        assert_eq!(said.len(), 1);
        assert!(said[0].contains("Server Members Intent"));
        assert!(revoked(&fake).is_empty());
    }

    #[tokio::test]
    async fn a_failed_revoke_is_told() {
        let (_d, core) = core();
        let fake = Fake { fail: true, ..big() };
        assert_eq!(unjail(&fake, &core, &roles(), "g", "7").await, "釈放に失敗したよ");
    }

    #[tokio::test]
    async fn the_scheduled_release_frees_its_own_sentence_only() {
        let (_d, core) = core();
        put(&core, "7", 2);
        let fake = big();
        assert_eq!(release(&fake, &core, &roles(), "g", "7", 1).await, None);
        assert!(revoked(&fake).is_empty());
        assert_eq!(stored::<Entry>(&core, KEY).len(), 1);
        assert_eq!(release(&fake, &core, &roles(), "g", "7", 2).await.unwrap(), "<@7>を釈放したよ");
        assert!(stored::<Entry>(&core, KEY).is_empty());
        // The roles are already off (8 has none of them): nothing to say.
        put(&core, "8", 3);
        assert_eq!(release(&fake, &core, &roles(), "g", "8", 3).await, None);
    }
}
