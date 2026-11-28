//! What the commands that talk to Discord besides answering use of `ioti_discord::Rest`, as a trait, so a test can put a
//! fake in its place (`Rest` itself needs a live connection).

use futures::future::BoxFuture;
use ioti_discord::{Button, Rest};

pub(super) trait Chat: Send + Sync {
    /// Sends `text` to the channel; returns the id of the message.
    fn send<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<String>>;
    fn send_buttons<'a>(
        &'a self,
        channel: &'a str,
        text: &'a str,
        buttons: &'a [Button],
    ) -> BoxFuture<'a, anyhow::Result<String>>;
    /// `None` keeps the text (the buttons); `Some(&[])` takes the buttons away.
    fn edit<'a>(
        &'a self,
        channel: &'a str,
        message: &'a str,
        text: Option<&'a str>,
        buttons: Option<&'a [Button]>,
    ) -> BoxFuture<'a, anyhow::Result<()>>;
}

impl Chat for Rest {
    fn send<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<String>> {
        Box::pin(Rest::send(self, channel, text))
    }

    fn send_buttons<'a>(
        &'a self,
        channel: &'a str,
        text: &'a str,
        buttons: &'a [Button],
    ) -> BoxFuture<'a, anyhow::Result<String>> {
        Box::pin(Rest::send_buttons(self, channel, text, buttons))
    }

    fn edit<'a>(
        &'a self,
        channel: &'a str,
        message: &'a str,
        text: Option<&'a str>,
        buttons: Option<&'a [Button]>,
    ) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(Rest::edit(self, channel, message, text, buttons))
    }
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;
    use std::sync::Mutex;
    use std::sync::atomic::{AtomicU64, Ordering};

    #[derive(Clone, Debug, PartialEq)]
    pub(in super::super) enum Event {
        Send(String, String),
        Buttons(String, String, Vec<Button>),
        Edit(String, String, Option<String>, Option<Vec<Button>>),
    }

    /// Records what is sent; message ids count up from 1. `fail` makes every call an error.
    #[derive(Default)]
    pub(in super::super) struct Fake {
        pub fail: bool,
        pub log: Mutex<Vec<Event>>,
        pub next: AtomicU64,
    }

    impl Fake {
        pub fn events(&self) -> Vec<Event> {
            self.log.lock().unwrap().clone()
        }

        /// (channel, text) of the plain sends.
        pub fn sent(&self) -> Vec<(String, String)> {
            (self.events().into_iter())
                .filter_map(|e| match e {
                    Event::Send(c, t) => Some((c, t)),
                    _ => None,
                })
                .collect()
        }

        fn record(&self, e: Event) -> anyhow::Result<String> {
            anyhow::ensure!(!self.fail, "Discord refused");
            self.log.lock().unwrap().push(e);
            Ok((self.next.fetch_add(1, Ordering::SeqCst) + 1).to_string())
        }
    }

    impl Chat for Fake {
        fn send<'a>(&'a self, channel: &'a str, text: &'a str) -> BoxFuture<'a, anyhow::Result<String>> {
            Box::pin(async move { self.record(Event::Send(channel.into(), text.into())) })
        }

        fn send_buttons<'a>(
            &'a self,
            channel: &'a str,
            text: &'a str,
            buttons: &'a [Button],
        ) -> BoxFuture<'a, anyhow::Result<String>> {
            Box::pin(async move { self.record(Event::Buttons(channel.into(), text.into(), buttons.to_vec())) })
        }

        fn edit<'a>(
            &'a self,
            channel: &'a str,
            message: &'a str,
            text: Option<&'a str>,
            buttons: Option<&'a [Button]>,
        ) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move {
                self.record(Event::Edit(channel.into(), message.into(), text.map(Into::into), buttons.map(<[_]>::to_vec)))
                    .map(drop)
            })
        }
    }
}
