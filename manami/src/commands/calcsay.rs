//! `/calcsay <expr>`: the result of `/calc` goes to the asker's relay channel, and the asker is told so.

use std::sync::Arc;

use ioti_core::Core;
use ioti_discord::{HostCall, HostCommand};

use super::chat::Chat;
use super::slash::{asker, opt};
use super::{Asker, Manami};

pub(super) fn register(core: &Core, m: &Manami) -> anyhow::Result<()> {
    let m = m.clone();
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "calcsay".into(),
            description: "calcの結果を代筆先に送信するよ！".into(),
            options: vec![opt("expr", "数式", true)],
            run: Arc::new(move |call: HostCall| {
                let m = m.clone();
                Box::pin(async move {
                    let who = asker(&call.core, call.user_id.clone());
                    let expr = call.options.get("expr").cloned().unwrap_or_default();
                    say(&m, &call.core, who, expr, &call.rest).await
                })
            }),
        },
    )
}

/// Evaluates on a blocking task, sends the result to the relay channel and answers what the asker is told.
async fn say(m: &Manami, core: &Arc<Core>, who: Asker, expr: String, chat: &dyn Chat) -> anyhow::Result<String> {
    let (m, core) = (m.clone(), core.clone());
    let out = tokio::task::spawn_blocking(move || m.calcsay(&core, &who, &expr)).await?;
    if let Some((room, text)) = out.relay.as_ref().and_then(|r| r.split_once('\n')) {
        // As before, a failed send does not change the answer.
        if let Err(e) = chat.send(room, text).await {
            tracing::warn!("calcsay: {e:#}");
        }
    }
    Ok(out.here.unwrap_or_default())
}

#[cfg(test)]
mod tests {
    use super::super::chat::tests::Fake;
    use super::super::tests::{core, manami};
    use super::*;

    fn who() -> Asker {
        Asker { id: "42".into(), name: "naot".into() }
    }

    #[tokio::test]
    async fn the_result_goes_to_the_relay_channel() {
        let (_d, core) = core();
        let m = manami(&core);
        let fake = Fake::default();
        // The default channel, until `/channel` sets one.
        assert_eq!(say(&m, &core, who(), "1+1".into(), &fake).await.unwrap(), "代筆先に「2」を送ったよ");
        m.channel(&core, &who(), "200");
        say(&m, &core, who(), "2*3".into(), &fake).await.unwrap();
        assert_eq!(fake.sent(), [("100".to_string(), "2".to_string()), ("200".to_string(), "6".to_string())]);
    }

    #[tokio::test]
    async fn an_error_is_told_and_nothing_is_sent() {
        let (_d, core) = core();
        let m = manami(&core);
        let fake = Fake::default();
        let out = say(&m, &core, who(), "zzz".into(), &fake).await.unwrap();
        assert!(out.ends_with("……だってさ。"));
        assert!(fake.sent().is_empty());
    }

    #[tokio::test]
    async fn without_a_relay_channel_it_says_so() {
        let (_d, core) = core();
        let mut m = manami(&core);
        m.default_channel = None;
        let fake = Fake::default();
        let out = say(&m, &core, who(), "1".into(), &fake).await.unwrap();
        assert_eq!(out, "代筆先が決まってないよ！　`!channel #チャンネル` で決めてね");
        assert!(fake.sent().is_empty());
    }

    #[tokio::test]
    async fn a_failed_send_still_answers() {
        let (_d, core) = core();
        let m = manami(&core);
        let fake = Fake { fail: true, ..Fake::default() };
        assert_eq!(say(&m, &core, who(), "1+1".into(), &fake).await.unwrap(), "代筆先に「2」を送ったよ");
    }
}
