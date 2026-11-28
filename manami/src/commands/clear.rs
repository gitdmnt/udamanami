//! `/clear` (旧 `clear.rs`): the channel's conversation starts over. The old bot emptied the channel's buffer; here
//! the thread starts a new epoch (`thread::bump_epoch`), so what was said before is no longer in the context.

use std::sync::Arc;

use ioti_core::{Core, thread};
use ioti_discord::HostCommand;

const DONE: &str = "1……2の……ポカン！";

fn clear(core: &Core, thread_id: i64) -> anyhow::Result<String> {
    thread::bump_epoch(core, thread_id)?;
    Ok(DONE.to_owned())
}

pub(super) fn register(core: &Core) -> anyhow::Result<()> {
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "clear".into(),
            description: "チャンネルの会話ログを忘れるよ！".into(),
            options: vec![],
            run: Arc::new(|call| Box::pin(async move { clear(&call.core, call.thread_id) })),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn starts_a_new_epoch_and_answers() {
        let (_d, core) = super::super::jail::tests::core();
        let t = thread::create(&core, None).unwrap();
        let before = thread::bump_epoch(&core, t).unwrap();
        assert_eq!(clear(&core, t).unwrap(), "1……2の……ポカン！");
        assert_eq!(thread::bump_epoch(&core, t).unwrap(), before + 2);
    }
}
