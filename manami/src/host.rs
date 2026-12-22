//! The host side of the Core: settings, conversations and the Discord connection.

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
    core.add_image_root(core.data_dir.join("work"));
    if let Err(e) = register_comfyui(core) {
        tracing::warn!("ComfyUI setup: {e:#}");
    }
    if let Err(e) = register_voisona(core) {
        tracing::warn!("OpenVoiSona setup: {e:#}");
    }
    if let Err(e) = register_open25ch(core) {
        tracing::warn!("open25ch setup: {e:#}");
    }
    if let Err(e) = write_new(&skill_path(core, "self-extension"), include_str!("../self-extension/SKILL.md")) {
        tracing::warn!("self-extension skill: {e:#}");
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

fn register_comfyui(core: &Core) -> anyhow::Result<()> {
    register_stdio_mcp(core, "comfyui", include_str!("../comfyui_mcp.py"), "comfyui-image-generation", include_str!("../comfyui-image-generation/SKILL.md"))
}

fn register_voisona(core: &Core) -> anyhow::Result<()> {
    register_stdio_mcp(core, "voisona", include_str!("../voisona_mcp.py"), "voisona-speech", include_str!("../voisona-speech/SKILL.md"))
}

/// Registers おーぷん2.5ちゃんねる for bot 0 as the HTTP MCP server `open25ch`, without a token, and writes its skill
/// when it is missing.
fn register_open25ch(core: &Core) -> anyhow::Result<()> {
    write_new(&skill_path(core, "open25ch"), include_str!("../open25ch/SKILL.md"))?;
    upsert_mcp_server(core, ioti_core::mcp_config::ServerConfig {
        name: "open25ch".into(),
        bot_ids: vec![0],
        connection: ioti_core::mcp_config::Connection::Http {
            url: "https://open25ch.udama.net/mcp".into(),
            token: None,
            oauth: None,
        },
    })
}

fn skill_path(core: &Core, name: &str) -> PathBuf {
    core.data_dir.join("skills").join(name).join("SKILL.md")
}

/// Writes `text` to `path`, creating its directory, unless the file exists (Manami may have edited it).
fn write_new(path: &Path, text: &str) -> anyhow::Result<()> {
    if path.exists() {
        return Ok(());
    }
    std::fs::create_dir_all(path.parent().unwrap())?;
    std::fs::write(path, text)?;
    Ok(())
}

/// Writes `mcp/<name>_mcp.py` and its skill into the data directory when they are missing and registers the script
/// for bot 0 as the MCP server `name`, run with the work directory as its argument, replacing an earlier entry of
/// that name.
fn register_stdio_mcp(core: &Core, name: &str, script: &str, skill_name: &str, skill_text: &str) -> anyhow::Result<()> {
    let server = core.data_dir.join("mcp").join(format!("{name}_mcp.py"));
    write_new(&server, script)?;
    write_new(&skill_path(core, skill_name), skill_text)?;
    upsert_mcp_server(core, ioti_core::mcp_config::ServerConfig {
        name: name.into(),
        bot_ids: vec![0],
        connection: ioti_core::mcp_config::Connection::Stdio {
            command: "python3".into(),
            args: vec![server.to_string_lossy().into_owned(), core.data_dir.join("work").to_string_lossy().into_owned()],
            env: Default::default(),
        },
    })
}

/// Puts `entry` into the MCP settings, replacing an earlier server of its name and keeping the rest.
fn upsert_mcp_server(core: &Core, entry: ioti_core::mcp_config::ServerConfig) -> anyhow::Result<()> {
    let mut config: ioti_core::mcp_config::Config = core.db.setting(ioti_core::mcp_config::KEY)?.unwrap_or_default();
    if let Some(existing) = config.servers.iter_mut().find(|s| s.name == entry.name) {
        *existing = entry;
    } else {
        config.servers.push(entry);
    }
    core.db.set_setting(ioti_core::mcp_config::KEY, &config)?;
    Ok(())
}

/// The main conversation; linked to `all` on each call (`link_scope` is idempotent) because the database's backfill
/// skips threads without a platform, and `conversation_search` reads only linked threads.
fn main_thread(core: &Core) -> anyhow::Result<i64> {
    let id = match core.db.setting::<i64>(MAIN_KEY)? {
        Some(id) => id,
        None => {
            let id = thread::create(core, None)?;
            core.db.set_setting(MAIN_KEY, &id)?;
            id
        }
    };
    thread::link_scope(core, id, ioti_core::scopes::ScopeRef::ALL)?;
    Ok(id)
}

impl Setup for Host {
    fn turn(&self, core: &Core, _thread_id: i64) -> anyhow::Result<TurnSetup> {
        let c = &self.config.read().unwrap();
        Ok(TurnSetup {
            name: c.name.clone(),
            title: String::new(),
            role_prompt: "`bash` runs in a podman sandbox: `/work` is your working directory, `/skills` and `/mcp` are writable, \
                          `/skills-bundled` and `/tool-outputs` (this conversation's spilled tool outputs) are read-only. \
                          Discord attachments are saved automatically under `.user_uploaded/` in your working directory; \
                          the message line names the saved file."
                .to_string(),
            model: c.model.clone(),
            effort: c.effort,
            roles: c.roles.clone(),
            soul: c.soul(core),
            cwd: core.data_dir.join("work"),
            without: vec![],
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
        static CHANNEL_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());
        let _guard = CHANNEL_LOCK.lock().unwrap();
        let existing = thread::find_channel(core, channel)?;
        let id = thread::ensure_channel(core, channel, initial)?;
        if existing.is_none() {
            thread::set_tools(core, id, None)?;
        }
        thread::link_scope(core, id, ioti_core::scopes::ScopeRef::ALL)?;
        Ok(id)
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
        assert_eq!(c.roles.get("image").and_then(|r| r.model.as_deref()), Some("openai-codex/gpt-image-2"));
    }

    #[test]
    fn comfyui_registration_preserves_other_mcp_settings() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        let original = serde_json::json!({"servers": [{"name": "other", "bot_ids": [9], "connection": {"transport": "http", "url": "http://localhost:1234", "token": null}}], "projects": [{"project_id": 2, "server": "other", "vault_root": "/tmp", "folder": "", "brief": []}]});
        core.db.set_setting(ioti_core::mcp_config::KEY, &original).unwrap();
        register_comfyui(&core).unwrap();
        register_comfyui(&core).unwrap();
        let actual: serde_json::Value = core.db.setting(ioti_core::mcp_config::KEY).unwrap().unwrap();
        assert_eq!(actual["servers"][0], original["servers"][0]);
        assert_eq!(actual["projects"], original["projects"]);
        assert_eq!(actual["servers"].as_array().unwrap().len(), 2);
        assert_eq!(actual["servers"][1]["bot_ids"], serde_json::json!([0]));
        assert!(dir.path().join("mcp/comfyui_mcp.py").exists());
        assert!(dir.path().join("skills/comfyui-image-generation/SKILL.md").exists());
    }

    #[test]
    fn voisona_registration_keeps_comfyui_and_other_mcp_settings() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        let original = serde_json::json!({"servers": [{"name": "other", "bot_ids": [9], "connection": {"transport": "http", "url": "http://localhost:1234", "token": null}}], "projects": []});
        core.db.set_setting(ioti_core::mcp_config::KEY, &original).unwrap();
        register_comfyui(&core).unwrap();
        register_voisona(&core).unwrap();
        register_voisona(&core).unwrap();
        let actual: serde_json::Value = core.db.setting(ioti_core::mcp_config::KEY).unwrap().unwrap();
        let servers = actual["servers"].as_array().unwrap();
        assert_eq!(servers.len(), 3);
        assert_eq!(servers[0], original["servers"][0]);
        assert_eq!(servers[1]["name"], "comfyui");
        assert_eq!(servers[2]["name"], "voisona");
        assert_eq!(servers[2]["bot_ids"], serde_json::json!([0]));
        let server = dir.path().join("mcp/voisona_mcp.py");
        let args = serde_json::json!([server.to_string_lossy(), dir.path().join("work").to_string_lossy()]);
        assert_eq!(servers[2]["connection"]["args"], args);
        assert_eq!(std::fs::read_to_string(&server).unwrap(), include_str!("../voisona_mcp.py"));
        assert!(dir.path().join("skills/voisona-speech/SKILL.md").exists());
    }

    #[test]
    fn mcp_scripts_and_skills_edited_in_the_data_dir_are_kept() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        register_voisona(&core).unwrap();
        let server = dir.path().join("mcp/voisona_mcp.py");
        let skill = dir.path().join("skills/voisona-speech/SKILL.md");
        std::fs::write(&server, "# edited").unwrap();
        std::fs::write(&skill, "edited").unwrap();
        register_voisona(&core).unwrap();
        assert_eq!(std::fs::read_to_string(&server).unwrap(), "# edited");
        assert_eq!(std::fs::read_to_string(&skill).unwrap(), "edited");
        let actual: serde_json::Value = core.db.setting(ioti_core::mcp_config::KEY).unwrap().unwrap();
        assert_eq!(actual["servers"][0]["connection"]["args"][0], server.to_string_lossy().as_ref());
    }

    #[test]
    fn open25ch_is_an_http_server_without_a_token_and_keeps_other_mcp_settings() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        let original = serde_json::json!({"servers": [{"name": "other", "bot_ids": [9], "connection": {"transport": "http", "url": "http://localhost:1234", "token": null}}], "projects": []});
        core.db.set_setting(ioti_core::mcp_config::KEY, &original).unwrap();
        register_open25ch(&core).unwrap();
        let skill = dir.path().join("skills/open25ch/SKILL.md");
        assert_eq!(std::fs::read_to_string(&skill).unwrap(), include_str!("../open25ch/SKILL.md"));
        std::fs::write(&skill, "edited").unwrap();
        register_open25ch(&core).unwrap();
        assert_eq!(std::fs::read_to_string(&skill).unwrap(), "edited");
        let actual: serde_json::Value = core.db.setting(ioti_core::mcp_config::KEY).unwrap().unwrap();
        let servers = actual["servers"].as_array().unwrap();
        assert_eq!(servers.len(), 2);
        assert_eq!(servers[0], original["servers"][0]);
        assert_eq!(servers[1]["name"], "open25ch");
        assert_eq!(servers[1]["bot_ids"], serde_json::json!([0]));
        assert_eq!(servers[1]["connection"], serde_json::json!({"transport": "http", "url": "https://open25ch.udama.net/mcp", "token": null}));
    }

    #[test]
    fn the_self_extension_skill_is_written_only_when_missing() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        register(&core, config(r#"{"model": "anthropic/claude-haiku-4-5"}"#).unwrap());
        let skill = dir.path().join("skills/self-extension/SKILL.md");
        assert_eq!(std::fs::read_to_string(&skill).unwrap(), include_str!("../self-extension/SKILL.md"));
        std::fs::write(&skill, "edited").unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        register(&core, config(r#"{"model": "anthropic/claude-haiku-4-5"}"#).unwrap());
        assert_eq!(std::fs::read_to_string(&skill).unwrap(), "edited");
    }

    #[test]
    fn workspace_images_are_allowed_in_discord_replies() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        register(&core, config(r#"{"model": "anthropic/claude-haiku-4-5"}"#).unwrap());
        assert_eq!(core.image_roots(), vec![dir.path().join("work")]);
        let work = dir.path().join("work");
        std::fs::create_dir_all(&work).unwrap();
        let png = b"\x89PNG\r\n\x1a\nimage";
        std::fs::write(work.join("image.png"), png).unwrap();
        std::fs::write(dir.path().join("outside.png"), png).unwrap();
        let roots = ioti_core::reply::Roots::new(work, dir.path().join("outputs"), core.image_roots());
        let reply = ioti_core::reply::prepare_public(
            "![inside](image.png) ![outside](../outside.png) ![[image.png]]",
            &[],
            &roots,
            ioti_core::i18n::Lang::Ja,
        );
        assert_eq!(reply.images.len(), 1);
        assert_eq!(reply.images[0].data, png);
        assert!(reply.text.contains("![outside](../outside.png)"));
        assert!(reply.text.contains("![[image.png]]"));
    }

    #[test]
    fn tools_are_no_longer_a_setting() {
        assert!(config(r#"{"model": "openai-codex/x"}"#).is_ok());
        let e = config(r#"{"model": "openai-codex/x", "tools": ["web_search"]}"#).unwrap_err().to_string();
        assert!(e.contains("tools"), "{e}");
    }

    #[test]
    fn turns_exclude_no_tools() {
        let dir = tempfile::tempdir().unwrap();
        let catalog = Arc::new(ioti_router::Catalog::load(&dir.path().join("custom-models.json")).unwrap());
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            catalog,
        )
        .unwrap();
        let settings = config(include_str!("../../infra/udasaba/config.example.json")).unwrap();
        let host = Host { config: Arc::new(RwLock::new(settings)) };
        let turn = host.turn(&core, 1).unwrap();
        assert!(turn.without.is_empty());
        assert_eq!(turn.roles.get("image").and_then(|r| r.model.as_deref()), Some("openai-codex/gpt-image-2"));
    }

    #[test]
    fn new_channels_have_no_tool_list_and_existing_lists_are_kept() {
        let dir = tempfile::tempdir().unwrap();
        let catalog = Arc::new(ioti_router::Catalog::load(&dir.path().join("custom-models.json")).unwrap());
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            catalog,
        ).unwrap();
        let settings = config(r#"{"model": "openai-codex/x"}"#).unwrap();
        let host = Host { config: Arc::new(RwLock::new(settings)) };
        let channel = thread::Channel { platform: "discord".into(), address: "1/2".into(), label: "test".into() };
        let id = host.channel_thread(&core, BOT, &channel, &["web_search".into()]).unwrap();
        assert_eq!(thread::tools(&core, id).unwrap(), None);
        let allowed = ioti_core::tools::lists::allowed(&core, &ioti_core::tools::Turn {
            thread_id: id, channel: Some(&channel), speakers: &[],
        }).unwrap();
        for name in ["read", "write", "edit", "grep", "glob", "bash", "image_generate", "task_create"] {
            assert!(allowed.permits(name));
        }
        thread::set_tools(&core, id, Some(&["web_search".into()])).unwrap();
        assert_eq!(host.channel_thread(&core, BOT, &channel, &[]).unwrap(), id);
        assert_eq!(thread::tools(&core, id).unwrap(), Some(vec!["web_search".into()]));
    }

    #[test]
    fn conversations_are_linked_to_all_and_searchable_from_each_other() {
        let dir = tempfile::tempdir().unwrap();
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ioti_router::ScriptedLlm::new([])),
            Arc::new(ioti_router::Catalog::from_models(vec![])),
        ).unwrap();
        let settings = config(r#"{"model": "openai-codex/x"}"#).unwrap();
        let host = Host { config: Arc::new(RwLock::new(settings)) };
        let main = host.main_thread(&core, BOT).unwrap();
        assert_eq!(host.main_thread(&core, BOT).unwrap(), main);
        let general = thread::Channel { platform: "discord".into(), address: "1/2".into(), label: "#general".into() };
        let other = thread::Channel { platform: "discord".into(), address: "1/3".into(), label: "#other".into() };
        let a = host.channel_thread(&core, BOT, &general, &[]).unwrap();
        let b = host.channel_thread(&core, BOT, &other, &[]).unwrap();
        assert_eq!(host.channel_thread(&core, BOT, &general, &[]).unwrap(), a);
        let linked: Vec<i64> = core.db.with(|c| {
            let mut q = c.prepare("SELECT thread_id FROM thread_scopes WHERE scope_kind = 'all' AND scope_id = 0 ORDER BY thread_id")?;
            let rows = q.query_map([], |r| r.get(0))?;
            Ok(rows.collect::<rusqlite::Result<_>>()?)
        }).unwrap();
        assert_eq!(linked, vec![main, a, b]);
        for (id, word) in [(main, "maincanary"), (a, "generalcanary"), (b, "othercanary")] {
            let msg = ioti_router::Message::User {
                content: vec![ioti_router::Content::Text { text: word.into() }],
                timestamp: ioti_core::now_ms(),
            };
            thread::append_input(&core, id, &msg, "human").unwrap();
        }
        for (id, channel) in [(main, None), (a, Some(&general)), (b, Some(&other))] {
            let turn = ioti_core::tools::Turn { thread_id: id, channel, speakers: &[] };
            let threads = thread::readable_threads(&core, &turn, None, None).unwrap();
            assert_eq!(threads, vec![main, a, b]);
            for (there, word) in [(main, "maincanary"), (a, "generalcanary"), (b, "othercanary")] {
                let hits = thread::search_threads(&core, &threads, word, 10).unwrap();
                assert_eq!(hits.iter().map(|h| h.thread_id).collect::<Vec<_>>(), vec![there], "{word} from {id}");
            }
        }
    }
}
