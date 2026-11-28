//! `/channel <channel>`: the channel the asker's DMs and `/calcsay` are relayed to.

use std::sync::Arc;

use ioti_core::Core;
use ioti_discord::{HostCall, HostCommand, HostOption, OptionKind};

use super::Manami;
use super::slash::asker;

pub(super) fn register(core: &Core, m: &Manami) -> anyhow::Result<()> {
    let m = m.clone();
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "channel".into(),
            description: "代筆先のチャンネルを指定するよ！".into(),
            options: vec![HostOption {
                kind: OptionKind::Channel,
                ..super::slash::opt("channel", "代筆先のチャンネルを指定するよ！", true)
            }],
            run: Arc::new(move |call: HostCall| {
                let m = m.clone();
                Box::pin(async move {
                    let core = call.core.clone();
                    let out = tokio::task::spawn_blocking(move || {
                        let who = asker(&core, call.user_id);
                        // The picker gives the channel's id; none given tells the present one.
                        m.channel(&core, &who, call.options.get("channel").map_or("", String::as_str))
                    })
                    .await?;
                    Ok(out)
                })
            }),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::super::tests::{core, manami};
    use super::super::Asker;

    #[test]
    fn the_channel_is_set_and_told() {
        let (_d, core) = core();
        let m = manami(&core);
        let who = Asker { id: "42".into(), name: "naot".into() };
        // None given: the present one (the default until one is set).
        assert_eq!(m.channel(&core, &who, ""), "今は<#100>で代筆してるよ");
        assert_eq!(m.channel(&core, &who, "200"), "送信先を<#200>に設定したよ");
        assert_eq!(m.channel(&core, &who, ""), "今は<#200>で代筆してるよ");
        // Another person keeps the default.
        let other = Asker { id: "7".into(), name: "x".into() };
        assert_eq!(m.channel(&core, &other, ""), "今は<#100>で代筆してるよ");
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
