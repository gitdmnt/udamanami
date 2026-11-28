//! `/unjail <user>` and the release `/jail` schedules (旧 `unjail.rs`). The roles come off, and the entry leaves the
//! table of `jail`.
//!
//! The old command asked Discord whether the member still had a jail role; ioti-discord's `Rest` cannot read a
//! member, so what is in the table (`jail::KEY`) says who is jailed.

use ioti_core::Core;
use ioti_discord::{HostCommand, HostOption, OptionKind};

use super::jail::{Discord, Roles, KEY, Entry};
use super::{edit, stored};

/// Takes the roles off `user` if the table has him, and forgets him. With `id`, only when it is the sentence that
/// scheduled this release (a later `/jail` replaced it otherwise). Returns what to tell the channel, None when
/// nothing was done. A failure keeps the entry, so the next start's amnesty tries again.
pub(super) async fn release<D: Discord>(
    d: &D,
    core: &Core,
    roles: &Roles,
    user: &str,
    id: Option<u64>,
) -> Option<String> {
    let entry: Entry = stored::<Entry>(core, KEY).remove(user)?;
    if id.is_some_and(|id| id != entry.id) {
        return None;
    }
    for role in [&roles.mark, &roles.main] {
        if d.revoke(&entry.guild, user, role).await.is_err() {
            return Some("釈放に失敗したよ".to_owned());
        }
    }
    if let Err(e) = edit::<Entry>(core, KEY, |m| {
        m.remove(user);
    }) {
        tracing::warn!("jail table: {e:#}");
    }
    Some(format!("<@{user}>を釈放したよ"))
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
                    let Some(user) = call.options.get("user") else {
                        return Ok("誰？".to_owned());
                    };
                    Ok(release(&call.rest, &call.core, &roles, user, None)
                        .await
                        .unwrap_or_else(|| "その人は収監されてないよ".to_owned()))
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
            m.insert(user.into(), Entry { guild: "g".into(), id, end_ms: 0 });
        })
        .unwrap();
    }

    #[tokio::test]
    async fn releases_a_jailed_user_and_forgets_him() {
        let (_d, core) = core();
        put(&core, "5", 1);
        let fake = Fake::default();
        assert_eq!(release(&fake, &core, &roles(), "5", None).await.unwrap(), "<@5>を釈放したよ");
        assert_eq!(*fake.log.lock().unwrap(), ["revoke g 5 10", "revoke g 5 20"]);
        assert!(stored::<Entry>(&core, KEY).is_empty());
        // Nobody is left to release.
        assert_eq!(release(&fake, &core, &roles(), "5", None).await, None);
    }

    #[tokio::test]
    async fn a_release_of_an_older_sentence_does_nothing() {
        let (_d, core) = core();
        put(&core, "5", 2);
        let fake = Fake::default();
        assert_eq!(release(&fake, &core, &roles(), "5", Some(1)).await, None);
        assert!(fake.log.lock().unwrap().is_empty());
        assert_eq!(stored::<Entry>(&core, KEY).len(), 1);
        assert!(release(&fake, &core, &roles(), "5", Some(2)).await.is_some());
    }

    #[tokio::test]
    async fn a_failure_keeps_the_entry() {
        let (_d, core) = core();
        put(&core, "5", 1);
        let fake = Fake { fail: true, ..Default::default() };
        assert_eq!(release(&fake, &core, &roles(), "5", None).await.unwrap(), "釈放に失敗したよ");
        assert_eq!(stored::<Entry>(&core, KEY).len(), 1);
    }
}
