//! うだまなみ as a host of ioti-core (design-multi-speaker P11): one bot, Discord's entrance from ioti-discord, the
//! conversations, memory and tools from core, and udamanami's own `!` commands in core's input hook (`commands`).
//!
//! - `manami` (or `manami run`): opens the Core in the data directory and runs until killed.
//! - `manami set-key discord-bot-1`: reads the Discord bot token from stdin into the credential store. Off macOS the
//!   store is `auth.json`, mode 0600, in the data directory. There is no API-key path for the models.
//! - `manami login <codex|antigravity-cli|anthropic>`: a subscription login into the same store (`login`); the router
//!   refreshes the token before it expires and writes the new one back there.
//!
//! The data directory is `$MANAMI_DATA_DIR`, else `$XDG_DATA_HOME/udamanami`, else `~/.local/share/udamanami`. It
//! holds `harness.db`, `auth.json`, `config.json` (`host::Config`) and `SOUL.md`.

mod cargo;
mod commands;
mod gh;
mod host;
mod login;
mod switch;
mod tasks;

// Ported as they were from the old serenity bot; kept as they were, so left out of clippy's style checks.
#[allow(clippy::all, dead_code)]
mod calculator;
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
    let path = dir.join("auth.json");
    drop_retired_api_keys(&path)
        .with_context(|| format!("dropping the retired API keys from {}", path.display()))?;
    let auth = AuthStore::open(&path, KEYCHAIN_SERVICE)
        .with_context(|| format!("opening the credential store in {}", dir.display()))?;
    Ok(Arc::new(auth))
}

/// The model providers that once took an API key. The keys are not read any more: they are taken out of `auth.json`
/// before the store opens it (so an OAuth login of the same provider stays).
const RETIRED_API_KEYS: &[&str] = &["anthropic", "openai"];

fn drop_retired_api_keys(path: &std::path::Path) -> anyhow::Result<()> {
    let Ok(text) = std::fs::read_to_string(path) else {
        return Ok(());
    };
    let Ok(mut json) = serde_json::from_str::<serde_json::Value>(&text) else {
        return Ok(()); // The store reports a corrupt file itself.
    };
    let Some(keys) = json.get_mut("api_keys").and_then(|k| k.as_object_mut()) else {
        return Ok(());
    };
    let dropped: Vec<&str> =
        RETIRED_API_KEYS.iter().copied().filter(|p| keys.remove(*p).is_some()).collect();
    if !dropped.is_empty() {
        tracing::warn!("dropped the API keys of {dropped:?} from {}: use `manami login`", path.display());
        // Overwrites in place, so the file keeps its mode (0600).
        std::fs::write(path, serde_json::to_vec_pretty(&json)?)?;
    }
    Ok(())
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
            "usage: manami [run] | manami set-key <provider> | manami login <codex|antigravity-cli|anthropic>"
        ),
    }
}

/// Stores the secret read from stdin (never from the arguments, which end up in the shell history).
fn set_key(dir: &std::path::Path, provider: &str) -> anyhow::Result<()> {
    check_set_key(provider)?;
    let auth = open_auth(dir)?;
    eprintln!("paste the secret for `{provider}`, then press Enter and Ctrl-D:");
    let mut secret = String::new();
    std::io::stdin().read_to_string(&mut secret)?;
    auth.set_api_key(provider, secret.trim())?;
    eprintln!("stored `{provider}` in {}", dir.join("auth.json").display());
    Ok(())
}

/// The models take no API key: `anthropic` is a Claude subscription (`manami login anthropic`).
fn check_set_key(provider: &str) -> anyhow::Result<()> {
    if RETIRED_API_KEYS.contains(&provider) {
        anyhow::bail!(
            "`manami set-key {provider}` is gone: models are used through a subscription login (`manami login <codex|antigravity-cli|anthropic>`)"
        );
    }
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
        tasks::recover(&core)?;
        tasks::register(&core)?;
        tracing::info!(
            "core open: data {}, bot `{}`, model {}",
            dir.display(),
            config.name,
            config.model
        );
        check_credentials(&auth, &config).await;
        log_discord(&core, &config);
        ioti_core::turns::start(core.clone());
        ioti_core::routines::start(core.clone());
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
            _ => "manami login anthropic".to_string(),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn set_key_refuses_model_providers() {
        assert!(check_set_key("openai").is_err());
        assert!(check_set_key("anthropic").is_err());
        assert!(check_set_key("discord-bot-1").is_ok());
    }

    #[test]
    fn retired_api_keys_are_dropped_but_logins_stay() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("auth.json");
        std::fs::write(
            &path,
            r#"{"api_keys":{"openai":"sk-a","anthropic":"sk-b","discord-bot-1":"t"},"oauth":{"anthropic":{"access":"a","refresh":"r","expires":1}}}"#,
        )
        .unwrap();
        drop_retired_api_keys(&path).unwrap();
        let json: serde_json::Value = serde_json::from_slice(&std::fs::read(&path).unwrap()).unwrap();
        assert_eq!(json["api_keys"], serde_json::json!({"discord-bot-1": "t"}));
        assert_eq!(json["oauth"]["anthropic"]["refresh"], "r");
        drop_retired_api_keys(&dir.path().join("none.json")).unwrap();
    }
}
