//! うだまなみ as a host of ioti-core (design-multi-speaker P11): one bot, Discord's entrance from ioti-discord, the
//! conversations, memory and tools from core, and udamanami's own `!` commands in core's input hook (`commands`).
//!
//! - `manami` (or `manami run`): opens the Core in the data directory and runs until killed.
//! - `manami set-key <provider>`: reads a secret from stdin into the credential store (`anthropic`, `openai`,
//!   `discord-bot-1`). Off macOS the store is `auth.json`, mode 0600, in the data directory.
//! - `manami login <codex|antigravity-cli>`: a subscription login into the same store (`login`); the router refreshes
//!   the token before it expires and writes the new one back there.
//!
//! The data directory is `$MANAMI_DATA_DIR`, else `$XDG_DATA_HOME/udamanami`, else `~/.local/share/udamanami`. It
//! holds `harness.db`, `auth.json`, `config.json` (`host::Config`) and `SOUL.md`.

mod commands;
mod host;
mod login;

#[path = "../../app/src/calculator.rs"]
#[allow(clippy::all, dead_code)]
mod calculator;
#[path = "../../app/src/parser.rs"]
#[allow(clippy::all, dead_code)]
mod parser;

use std::io::Read as _;
use std::path::PathBuf;
use std::sync::Arc;

use anyhow::Context as _;
use ioti_core::{Core, CoreEvent};
use ioti_router::{AuthStore, Catalog, Router};

/// The Keychain service name; unused off macOS, where the secrets stay in the 0600 file.
const KEYCHAIN_SERVICE: &str = "net.udama.manami";

fn data_dir() -> anyhow::Result<PathBuf> {
    let var = |k: &str| std::env::var_os(k).filter(|v| !v.is_empty()).map(PathBuf::from);
    if let Some(d) = var("MANAMI_DATA_DIR") {
        return Ok(d);
    }
    if let Some(d) = var("XDG_DATA_HOME") {
        return Ok(d.join("udamanami"));
    }
    let home = var("HOME").context("neither MANAMI_DATA_DIR nor HOME is set")?;
    Ok(home.join(".local/share/udamanami"))
}

fn open_auth(dir: &std::path::Path) -> anyhow::Result<Arc<AuthStore>> {
    std::fs::create_dir_all(dir)?;
    ioti_router::auth::codex_version::init(dir);
    let auth = AuthStore::open(&dir.join("auth.json"), KEYCHAIN_SERVICE)
        .with_context(|| format!("opening the credential store in {}", dir.display()))?;
    Ok(Arc::new(auth))
}

fn main() -> anyhow::Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(
            tracing_subscriber::EnvFilter::try_from_default_env()
                .unwrap_or_else(|_| "info".into()),
        )
        // journald stamps each line itself.
        .without_time()
        .with_ansi(false)
        .init();
    let args: Vec<String> = std::env::args().skip(1).collect();
    let dir = data_dir()?;
    match args.iter().map(String::as_str).collect::<Vec<_>>()[..] {
        [] | ["run"] => run(dir),
        ["set-key", provider] => set_key(&dir, provider),
        ["login", provider] => login::run(&dir, open_auth(&dir)?, provider),
        _ => anyhow::bail!(
            "usage: manami [run] | manami set-key <provider> | manami login <codex|antigravity-cli>"
        ),
    }
}

/// Stores the secret read from stdin (never from the arguments, which end up in the shell history).
fn set_key(dir: &std::path::Path, provider: &str) -> anyhow::Result<()> {
    let auth = open_auth(dir)?;
    eprintln!("paste the secret for `{provider}`, then press Enter and Ctrl-D:");
    let mut secret = String::new();
    std::io::stdin().read_to_string(&mut secret)?;
    auth.set_api_key(provider, secret.trim())?;
    eprintln!("stored `{provider}` in {}", dir.join("auth.json").display());
    Ok(())
}

fn run(dir: PathBuf) -> anyhow::Result<()> {
    let rt = tokio::runtime::Runtime::new()?;
    rt.block_on(async move {
        let config = host::Config::load(&dir)?;
        let auth = open_auth(&dir)?;
        let catalog = Arc::new(Catalog::load(&dir.join("custom-models.json"))?);
        let llm = Arc::new(Router::new(catalog.clone(), auth.clone())?);
        let core = Core::open(
            dir.clone(),
            llm,
            catalog,
            auth.clone(),
            tokio::runtime::Handle::current(),
            &[&ioti_discord::SCHEMA],
            |core| host::register(core, config.clone()),
        )?;
        tracing::info!(
            "core open: data {}, bot `{}`, model {}",
            dir.display(),
            config.name,
            config.model
        );
        check_credentials(&auth, &config).await;
        log_discord(&core, &config);
        ioti_core::turns::start(core.clone());
        ioti_discord::start(core.clone());
        tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?
            .recv()
            .await;
        tracing::info!("stopping");
        anyhow::Ok(())
    })
}

/// Says in the log what is missing, since ioti-discord quietly stays off without a token.
async fn check_credentials(auth: &AuthStore, config: &host::Config) {
    let token = ioti_discord::token_key(host::BOT);
    if auth.credential(&token).await.is_none() {
        tracing::error!(
            "no Discord token: not connecting to Discord. Store it with `manami set-key {token}`."
        );
    }
    let provider = config.model.split('/').next().unwrap_or_default();
    if auth.credential(provider).await.is_none() {
        let how = match provider {
            "openai-codex" => "manami login codex".to_string(),
            "antigravity-cli" => "manami login antigravity-cli".to_string(),
            p => format!("manami set-key {p}"),
        };
        tracing::error!(
            "no credential for `{provider}` (the model {}): turns will fail. Store it with `{how}`.",
            config.model
        );
    }
}

/// Logs each change of the Discord connection (ioti-discord tells it only as an event), and greets the debug
/// channel once the bot is first online, as udamanami did at each start.
fn log_discord(core: &Arc<Core>, config: &host::Config) {
    let mut rx = core.events.subscribe();
    let weak = Arc::downgrade(core);
    let greet = config.debug_channel.clone();
    core.spawn(async move {
        let mut last = ioti_discord::Status::default();
        let mut greeted = false;
        while let Ok(ev) = rx.recv().await {
            let CoreEvent::DiscordChanged { bot_id } = ev else {
                continue;
            };
            let Some(core) = weak.upgrade() else { break };
            let s = ioti_discord::status(&core, bot_id);
            if s == last {
                continue;
            }
            match (s.state.as_str(), &s.error) {
                ("error", e) => tracing::error!("discord: stopped: {}", e.as_deref().unwrap_or("?")),
                (state, Some(e)) => tracing::warn!("discord: {state}: {e}"),
                (state, None) => tracing::info!(
                    "discord: {state} as {} in {} servers",
                    s.user.as_deref().unwrap_or("?"),
                    s.guilds
                ),
            }
            if s.state == "online" && !greeted {
                greeted = true;
                if let Some(channel) = &greet {
                    commands::greet(&core, bot_id, channel).await;
                }
            }
            last = s;
        }
    });
}
