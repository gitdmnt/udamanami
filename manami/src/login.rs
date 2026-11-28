//! `manami login <codex|antigravity-cli|anthropic>`: the router's subscription logins (`AuthStore::login`) on a server
//! without a screen. The URL goes to stdout, to be opened in a browser on another machine; what the login asks for
//! is read from stdin.
//!
//! - Codex (`openai-codex`): ChatGPT's OAuth calls back to localhost:1455 only. Forward that port from the machine
//!   with the browser (`ssh -L 1455:localhost:1455`) and the login completes by itself; without the forward the
//!   browser shows an error page, whose address (the redirect URL) can be pasted instead.
//! - Antigravity CLI: agy (`acp --login`) prints Google's URL and takes the code shown after the login, pasted.
//!   The router fetches agy into `~/.ioti/antigravity-cli/bin` the first time (`PI_AGY_PATH` names another).
//!
//! - Claude (`anthropic`, Pro/Max): the login page shows a code after the login (or the browser lands on
//!   localhost:54545, which `ssh -L 54545:localhost:54545` forwards); either the code or the redirect URL is pasted.
//!
//! The credential goes into `auth.json` (0600) with its refresh token; the service refreshes it before it expires
//! and writes the new one back. A running service reads the file at its start only, so restart it afterwards.

use std::io::{BufRead as _, Write as _};
use std::path::Path;
use std::sync::Arc;

use futures::future::BoxFuture;
use ioti_router::AuthStore;
use ioti_router::auth::LoginUi;

struct Terminal;

impl LoginUi for Terminal {
    fn open_url(&self, url: &str) {
        println!("\nopen this URL in a browser:\n\n{url}\n");
        let _ = std::io::stdout().flush();
    }

    fn show_device_code(&self, code: &str, url: &str) {
        println!("\nenter the code {code} at {url}\n");
        let _ = std::io::stdout().flush();
    }

    /// Reads one line on a thread of its own: the future is dropped when the browser's callback wins, and a
    /// blocked read must not keep the process alive then.
    fn prompt<'a>(&'a self, message: &'a str) -> BoxFuture<'a, anyhow::Result<String>> {
        println!("{message}:");
        let _ = std::io::stdout().flush();
        let (tx, rx) = tokio::sync::oneshot::channel();
        std::thread::spawn(move || {
            let mut line = String::new();
            let read = std::io::stdin().lock().read_line(&mut line);
            let _ = tx.send(match read {
                Ok(0) => Err(anyhow::anyhow!("cancelled")),
                Ok(_) => Ok(line),
                Err(e) => Err(e.into()),
            });
        });
        Box::pin(async move { rx.await.map_err(|_| anyhow::anyhow!("cancelled"))? })
    }
}

/// The router's provider id of a login name.
fn provider(name: &str) -> anyhow::Result<&'static str> {
    match name {
        "codex" | "openai-codex" => Ok("openai-codex"),
        "antigravity-cli" | "agy" => Ok("antigravity-cli"),
        "anthropic" | "claude" => Ok("anthropic"),
        _ => anyhow::bail!("no login for `{name}`: use `codex`, `antigravity-cli` or `anthropic`"),
    }
}

pub fn run(dir: &Path, auth: Arc<AuthStore>, name: &str) -> anyhow::Result<()> {
    let provider = provider(name)?;
    let rt = tokio::runtime::Runtime::new()?;
    rt.block_on(auth.login(provider, &Terminal))?;
    println!(
        "logged in to `{provider}`; stored in {}. Restart the service: systemctl --user restart manami",
        dir.join("auth.json").display()
    );
    // The prompt's thread may still wait on stdin.
    std::process::exit(0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn login_names() {
        assert_eq!(provider("codex").unwrap(), "openai-codex");
        assert_eq!(provider("antigravity-cli").unwrap(), "antigravity-cli");
        assert_eq!(provider("anthropic").unwrap(), "anthropic");
        assert!(provider("openai").is_err());
    }
}
