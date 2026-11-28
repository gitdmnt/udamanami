//! The host side of the Core: one bot (`BOT`), its settings (`Config`), its conversations (`Setup`) and its one
//! Discord connection (`ioti_discord::Connections`).
//!
//! Conversations: the main one (the owners' DMs and their mentions in servers that are not public) on a thread kept
//! in the setting `MAIN_KEY`, and one per channel of the public servers (`thread::ensure_channel`, the channel's
//! tool list from ioti-discord). Every turn runs with the same model and SOUL.md; `/model` and `/effort` change the
//! model and the effort between turns (`switch`).

use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use anyhow::Context as _;
use ioti_core::{Core, Setup, TurnSetup, roles, thread};
use serde::{Deserialize, Serialize};

/// The one connection: the bot id of Discord's entrance (`discord-bot-1` holds its token).
pub const BOT: i64 = 1;
const MAIN_KEY: &str = "manami_main_thread";
/// The model providers, all subscriptions (`manami login`). `anthropic` is Claude Pro/Max, not an API key.
pub const PROVIDERS: &[&str] = &["openai-codex", "antigravity-cli", "anthropic"];
const SOUL: &str = include_str!("../SOUL.md");

/// `config.json` in the data directory. Nothing secret: the keys and the token are in the credential store.
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Config {
    #[serde(default = "default_name")]
    pub name: String,
    /// `provider/id` of `PROVIDERS`.
    pub model: String,
    #[serde(default)]
    pub effort: Option<ioti_router::Effort>,
    /// Models of the background calls (`smol`, `judge`, ...); missing ones fall back to `model`.
    #[serde(default)]
    pub roles: roles::Roles,
    /// Where a DM is relayed (代筆) for someone who has not chosen with `!channel`.
    #[serde(default)]
    pub default_channel: Option<String>,
    /// Greeted at each start.
    #[serde(default)]
    pub debug_channel: Option<String>,
    /// Written to ioti-discord's `discord_bots` setting at each start (`guilds`, `default_mode`,
    /// `channels`, ...); None leaves the setting as it is.
    #[serde(default)]
    pub discord: Option<ioti_discord::BotConfig>,
    #[serde(default)]
    pub tasks: bool,
}

fn default_name() -> String {
    "うだまなみ".into()
}

impl Config {
    pub fn load(dir: &Path) -> anyhow::Result<Self> {
        let path = Self::path(dir);
        let text = std::fs::read_to_string(&path)
            .with_context(|| format!("reading {} (see infra/udasaba/config.example.json)", path.display()))?;
        let config: Self =
            serde_json::from_str(&text).with_context(|| format!("parsing {}", path.display()))?;
        config.check()?;
        Ok(config)
    }

    /// Only the models of `PROVIDERS`.
    fn check(&self) -> anyhow::Result<()> {
        let models = std::iter::once(&self.model).chain(self.roles.values().filter_map(|r| r.model.as_ref()));
        for m in models {
            let provider = m.split_once('/').map(|(p, _)| p);
            anyhow::ensure!(
                provider != Some("openai"),
                "model `{m}`: the provider `openai` (API key) is gone; use `openai-codex` (ChatGPT subscription, `manami login codex`), e.g. `openai-codex/gpt-5.6-luna`"
            );
            anyhow::ensure!(
                provider.is_some_and(|p| PROVIDERS.contains(&p)),
                "model `{m}`: the provider must be one of {PROVIDERS:?}"
            );
        }
        Ok(())
    }

    pub fn path(dir: &Path) -> PathBuf {
        dir.join("config.json")
    }

    fn soul(&self, core: &Core) -> PathBuf {
        core.data_dir.join("SOUL.md")
    }
}

/// The settings the turns read, shared with the slash commands that change them (`switch`).
pub type Shared = Arc<RwLock<Config>>;

pub(crate) struct Host {
    pub(crate) config: Shared,
}

/// Puts the host on a new Core: Discord's entrance, the conversations, the input hook, the Discord settings, and
/// SOUL.md when there is none yet.
pub fn register(core: &Arc<Core>, config: Config) {
    let soul = config.soul(core);
    if !soul.exists()
        && let Err(e) = std::fs::write(&soul, SOUL)
    {
        tracing::warn!("writing {}: {e}", soul.display());
    }
    if let Some(discord) = &config.discord {
        let map = std::collections::HashMap::from([(BOT.to_string(), discord)]);
        if let Err(e) = core.db.set_setting(ioti_discord::CONFIG_KEY, &map) {
            tracing::warn!("discord settings: {e:#}");
        }
    }
    ioti_discord::register(core, Arc::new(Connections));
    crate::commands::register(core, &config);
    let config = Arc::new(RwLock::new(config));
    if let Err(e) = crate::switch::register(core, config.clone()) {
        tracing::warn!("/model and /effort: {e:#}");
    }
    core.set_setup(Arc::new(Host { config })).expect("a new Core");
}

fn main_thread(core: &Core) -> anyhow::Result<i64> {
    if let Some(id) = core.db.setting::<i64>(MAIN_KEY)? {
        return Ok(id);
    }
    let id = thread::create(core, None)?;
    core.db.set_setting(MAIN_KEY, &id)?;
    Ok(id)
}

impl Setup for Host {
    fn turn(&self, core: &Core, _thread_id: i64) -> anyhow::Result<TurnSetup> {
        let c = &self.config.read().unwrap();
        Ok(TurnSetup {
            name: c.name.clone(),
            title: String::new(),
            role_prompt: String::new(),
            model: c.model.clone(),
            effort: c.effort,
            roles: c.roles.clone(),
            soul: c.soul(core),
            cwd: core.data_dir.join("work"),
            without: if c.tasks {
                ["read", "write", "edit", "grep", "glob", "bash"]
                    .into_iter().map(str::to_string).collect()
            } else {
                Vec::new()
            },
        })
    }

    fn conversations(&self, core: &Core) -> anyhow::Result<Vec<i64>> {
        let mut out = vec![main_thread(core)?];
        core.db.with(|c| {
            let mut q = c.prepare("SELECT id FROM threads WHERE address IS NOT NULL ORDER BY id")?;
            let ids = q.query_map([], |r| r.get::<_, i64>(0))?;
            for id in ids {
                out.push(id?);
            }
            Ok(())
        })?;
        Ok(out)
    }

    fn main_thread(&self, core: &Core, _connection: i64) -> anyhow::Result<i64> {
        main_thread(core)
    }

    fn channel_thread(
        &self,
        core: &Core,
        _connection: i64,
        channel: &thread::Channel,
        initial: &[String],
    ) -> anyhow::Result<i64> {
        thread::ensure_channel(core, channel, initial)
    }

    fn connection(&self, core: &Core, thread_id: i64) -> Option<i64> {
        thread::has_channel(core, thread_id)
            .ok()?
            .then_some(BOT)
    }
}

struct Connections;

impl ioti_discord::Connections for Connections {
    fn ids(&self, _core: &Core) -> anyhow::Result<Vec<i64>> {
        Ok(vec![BOT])
    }

    /// None on purpose: the bot's Discord name and avatar are kept in the Developer Portal, so ioti-discord neither
    /// overwrites them nor sends its first-DM greeting (both skip a connection without a profile).
    fn profile(&self, _core: &Core, _id: i64) -> anyhow::Result<ioti_discord::Profile> {
        anyhow::bail!("the profile is kept on Discord")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn config(json: &str) -> anyhow::Result<Config> {
        let c: Config = serde_json::from_str(json)?;
        c.check()?;
        Ok(c)
    }

    #[test]
    fn only_the_providers_models() {
        let e = config(r#"{"model": "openai/gpt-5.4-mini"}"#).unwrap_err().to_string();
        assert!(e.contains("openai-codex"), "{e}");
        assert!(config(r#"{"model": "openai-codex/x", "roles": {"smol": {"model": "openai/x"}}}"#).is_err());
        assert!(config(r#"{"model": "anthropic/claude-haiku-4-5"}"#).is_ok());
        assert!(config(r#"{"model": "openai-codex/gpt-5.6-luna"}"#).is_ok());
        assert!(config(r#"{"model": "antigravity-cli/gemini-3.8-flash"}"#).is_ok());
        assert!(config(r#"{"model": "google/gemini-3-pro"}"#).is_err());
        assert!(config(r#"{"model": "openai-codex/x", "roles": {"smol": {"model": "xai/grok"}}}"#).is_err());
    }

    #[test]
    fn the_example_config_reads() {
        let c = config(include_str!("../../infra/udasaba/config.example.json")).unwrap();
        assert!(c.discord.is_some());
    }

    #[test]
    fn tools_are_no_longer_a_setting() {
        assert!(config(r#"{"model": "openai-codex/x"}"#).is_ok());
        let e = config(r#"{"model": "openai-codex/x", "tools": ["web_search"]}"#).unwrap_err().to_string();
        assert!(e.contains("tools"), "{e}");
    }

    #[test]
    fn turns_hold_no_tool_back() {
        let dir = tempfile::tempdir().unwrap();
        let catalog = Arc::new(ioti_router::Catalog::load(&dir.path().join("custom-models.json")).unwrap());
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            catalog,
        )
        .unwrap();
        let settings = config(r#"{"model": "openai-codex/x"}"#).unwrap();
        let host = Host { config: Arc::new(RwLock::new(settings)) };
        assert!(host.turn(&core, 1).unwrap().without.is_empty());
        let config = config(r#"{"model": "openai-codex/x", "tasks": true}"#).unwrap();
        let host = Host { config: Arc::new(RwLock::new(config)) };
        let without = host.turn(&core, 1).unwrap().without;
        for name in ["read", "write", "edit", "grep", "glob", "bash"] {
            assert!(without.contains(&name.to_string()));
        }
    }
}
