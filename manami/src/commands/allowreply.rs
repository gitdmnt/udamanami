//! `/allowreply [rate]` (旧 `allowreply.rs`): whether the bot joins the talk of this channel by itself, and how
//! often. The old settings `reply_enabled` and `reply_rate` are the channel's `mode` (`Listen` or `Mention`) and
//! `reply_rate` of ioti-discord (`set_channel`), which the next message is judged by.
//!
//! With a rate: listening, at that percent. Without: the listening is toggled and the rate stays. A channel with
//! no setting follows the bot's `default_mode`, where the old bot listened only in the debug channel.

use std::sync::Arc;

use ioti_core::Core;
use ioti_core::platform::Mode;
use ioti_discord::{HostCommand, HostOption, OptionKind};

/// ioti-discord's rate when a channel has none.
const DEFAULT_RATE: u8 = 30;
const FAILED_TO_SET: &str = "設定に失敗しちゃった……もう一回試してみて";

fn talks(rate: impl std::fmt::Display) -> String {
    format!("うん！　これからは{rate}%くらいの確率でおはなしするね！")
}

fn allowreply(core: &Core, bot_id: i64, channel: &str, rate: Option<i64>) -> String {
    let set = |mode: Mode, rate: Option<u8>| {
        ioti_discord::set_channel(core, bot_id, channel, |c| {
            c.mode = Some(mode);
            if rate.is_some() {
                c.reply_rate = rate;
            }
        })
    };
    if let Some(rate) = rate {
        let rate = rate.clamp(0, 100) as u8;
        return match set(Mode::Listen, Some(rate)) {
            Ok(()) => talks(rate),
            Err(e) => {
                tracing::error!("allowreply: {e:#}");
                FAILED_TO_SET.to_owned()
            }
        };
    }
    let config = ioti_discord::config(core, bot_id);
    let enabled = config.channel_mode(channel) == Mode::Listen;
    let rate = config.channels.get(channel).and_then(|c| c.reply_rate).unwrap_or(DEFAULT_RATE);
    // The rate is left as it is.
    match set(if enabled { Mode::Mention } else { Mode::Listen }, None) {
        Ok(()) if !enabled => talks(rate),
        Ok(()) => "まなみには内緒のおはなしなの？　わかったよ、もー……".to_owned(),
        Err(e) => {
            tracing::error!("allowreply: {e:#}");
            FAILED_TO_SET.to_owned()
        }
    }
}

pub(super) fn register(core: &Core) -> anyhow::Result<()> {
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "allowreply".into(),
            description: "まなみがこのチャンネルで自分から話に参加する確率を設定するよ！".into(),
            options: vec![HostOption {
                name: "rate".into(),
                description: "反応確率(%). 未設定の場合はトグルで切り替え".into(),
                kind: OptionKind::Integer,
                min: Some(0),
                max: Some(100),
                ..Default::default()
            }],
            run: Arc::new(|call| {
                Box::pin(async move {
                    Ok(allowreply(&call.core, call.bot_id, &call.channel_id, call.integer("rate")))
                })
            }),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn state(core: &Core, ch: &str) -> (Mode, Option<u8>) {
        let c = ioti_discord::config(core, 1);
        (c.channel_mode(ch), c.channels.get(ch).and_then(|c| c.reply_rate))
    }

    #[test]
    fn a_rate_turns_listening_on_at_that_rate() {
        let (_d, core) = super::super::jail::tests::core();
        assert_eq!(allowreply(&core, 1, "c", Some(70)), "うん！　これからは70%くらいの確率でおはなしするね！");
        assert_eq!(state(&core, "c"), (Mode::Listen, Some(70)));
        assert_eq!(allowreply(&core, 1, "c", Some(0)), "うん！　これからは0%くらいの確率でおはなしするね！");
        assert_eq!(state(&core, "c"), (Mode::Listen, Some(0)));
    }

    #[test]
    fn without_a_rate_it_toggles_and_keeps_the_rate() {
        let (_d, core) = super::super::jail::tests::core();
        // A channel with no setting does not listen (the default mode is `mention`): the first toggle turns it on.
        assert_eq!(allowreply(&core, 1, "c", None), "うん！　これからは30%くらいの確率でおはなしするね！");
        assert_eq!(state(&core, "c").0, Mode::Listen);
        allowreply(&core, 1, "c", Some(80));
        assert_eq!(allowreply(&core, 1, "c", None), "まなみには内緒のおはなしなの？　わかったよ、もー……");
        assert_eq!(state(&core, "c"), (Mode::Mention, Some(80)));
        assert_eq!(allowreply(&core, 1, "c", None), "うん！　これからは80%くらいの確率でおはなしするね！");
        // Other channels are not touched.
        assert_eq!(state(&core, "d"), (Mode::Mention, None));
    }
}
