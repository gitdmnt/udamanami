//! `/model` and `/effort`: Discord's slash commands that change the bot's own model and effort (`config.json`'s `model`
//! and `effort`, the ones the main turns run with). Anyone who may use the bot may run them; the only check is the
//! role check ioti-discord makes before a host command.
//!
//! - `/model luna|terra|hydrogen|neon`: the Codex pair (`openai-codex`) and the Antigravity pair (`antigravity-cli`),
//!   both subscriptions. A model whose provider has no login yet is refused, with the `manami login` that fixes it.
//!   An effort the new model does not serve goes back to the new model's default (`default_effort`).
//! - `/effort <level>`: a level the current model serves (`Catalog::efforts`). Discord's choices are fixed when the
//!   commands are sent, so they list the levels of all four models, and the current model's own set is checked
//!   when the command runs.
//! - With no argument each tells the current value.
//!
//! A change is written to `config.json` (only its `model` and `effort`; the rest of the file stays as it is) and then
//! to the settings the turns read, so it holds from the next turn on and after a restart.

use std::sync::Arc;

use futures::future::BoxFuture;
use ioti_core::Core;
use ioti_discord::{HostCall, HostCommand, HostOption};
use ioti_router::{Catalog, Effort, thinking};

use crate::host::{Config, Shared};

/// The names `/model` offers, the router's model they stand for, and the `manami login` of its provider.
const MODELS: [(&str, &str, &str); 4] = [
    ("luna", "openai-codex/gpt-5.6-luna", "codex"),
    ("terra", "openai-codex/gpt-5.6-terra", "codex"),
    (
        "hydrogen",
        "antigravity-cli/gemini-4-hydrogen",
        "antigravity-cli",
    ),
    ("neon", "antigravity-cli/gemini-4-neon", "antigravity-cli"),
];

/// The effort a model runs at when the current one is not served by it: the catalog's own default level, else medium
/// (or the nearest served level).
fn default_effort(catalog: &Catalog, model: &ioti_router::Model) -> Option<Effort> {
    let compat = catalog.compat(model);
    thinking::thinking(model, &compat)
        .and_then(|t| t.default_level)
        .or_else(|| thinking::clamp(model, &compat, Effort::Medium))
}

/// The names shown for a model: its `/model` name, else the bare `provider/id`.
fn shown(model: &str) -> &str {
    MODELS.iter().find(|m| m.1 == model).map_or(model, |m| m.0)
}

/// Every level some `/model` model serves, least to most intensive.
fn all_efforts(catalog: &Catalog) -> Vec<Effort> {
    let served: Vec<Effort> = MODELS
        .iter()
        .filter_map(|m| catalog.get(m.1))
        .flat_map(|m| catalog.efforts(&m))
        .collect();
    Effort::ALL
        .into_iter()
        .filter(|e| served.contains(e))
        .collect()
}

pub fn register(core: &Core, config: Shared) -> anyhow::Result<()> {
    commands(&core.catalog, config)
        .into_iter()
        .try_for_each(|c| ioti_discord::add_command(core, c))
}

fn commands(catalog: &Catalog, config: Shared) -> Vec<HostCommand> {
    let choices = MODELS
        .iter()
        .map(|m| (m.0.to_string(), m.0.to_string()))
        .collect();
    let c = config.clone();
    let model_command = command(
        "model",
        "まなみのモデルを変える",
        "model",
        "どのモデルにするか",
        choices,
        move |call| {
            let c = c.clone();
            Box::pin(async move { model(&c, &call.core, call.options.get("model")) })
        },
    );
    let choices = all_efforts(catalog)
        .into_iter()
        .map(|e| (e.as_str().to_string(), e.as_str().to_string()))
        .collect();
    let effort_command = command(
        "effort",
        "まなみの reasoning effort を変える",
        "effort",
        "どの強さにするか",
        choices,
        move |call| {
            let c = config.clone();
            Box::pin(async move { effort(&c, &call.core, call.options.get("effort")) })
        },
    );
    vec![model_command, effort_command]
}

fn command(
    name: &str,
    description: &str,
    option: &str,
    option_description: &str,
    choices: Vec<(String, String)>,
    run: impl Fn(HostCall) -> BoxFuture<'static, anyhow::Result<String>> + Send + Sync + 'static,
) -> HostCommand {
    HostCommand {
        name: name.into(),
        description: description.into(),
        options: vec![HostOption {
            name: option.into(),
            description: option_description.into(),
            required: false,
            choices,
            ..Default::default()
        }],
        run: Arc::new(run),
    }
}

fn model(config: &Shared, core: &Core, asked: Option<&String>) -> anyhow::Result<String> {
    let Some(asked) = asked else {
        return Ok(format!(
            "いまのモデルは {} だよ",
            shown(&config.read().unwrap().model)
        ));
    };
    let Some(&(name, model_ref, login)) = MODELS.iter().find(|m| m.0 == asked) else {
        anyhow::bail!("`{asked}` というモデルは無いよ");
    };
    let model = core
        .catalog
        .get(model_ref)
        .ok_or_else(|| anyhow::anyhow!("`{model_ref}` がカタログに無いよ"))?;
    if !core.auth.has_credentials(&model) {
        return Ok(format!(
            "{name} は {} のログインがまだだから選べないよ。サーバーで `manami login {login}` を実行して、サービスを再起動してね",
            model.provider
        ));
    }
    let mut kept = None;
    update(config, &core.data_dir, |c| {
        c.model = model_ref.to_string();
        if let Some(e) = c.effort
            && !core.catalog.efforts(&model).contains(&e)
        {
            kept = Some(e);
            c.effort = default_effort(&core.catalog, &model);
        }
    })?;
    let now = config.read().unwrap().effort;
    Ok(match kept {
        Some(e) => format!(
            "モデルを {name} に変えたよ。{name} は effort {} を受け付けないから、既定の {} に戻したよ",
            e.as_str(),
            now.map_or("なし", Effort::as_str)
        ),
        None => format!("モデルを {name} に変えたよ"),
    })
}

fn effort(config: &Shared, core: &Core, asked: Option<&String>) -> anyhow::Result<String> {
    let (model, current) = {
        let c = config.read().unwrap();
        (c.model.clone(), c.effort)
    };
    let Some(asked) = asked else {
        return Ok(format!(
            "いまの effort は {} だよ",
            current.map_or("未設定", Effort::as_str)
        ));
    };
    let model = core
        .catalog
        .get(&model)
        .ok_or_else(|| anyhow::anyhow!("`{model}` がカタログに無いよ"))?;
    let served = core.catalog.efforts(&model);
    let Some(e) = Effort::parse(asked).filter(|e| served.contains(e)) else {
        let list: Vec<&str> = served.iter().map(|e| e.as_str()).collect();
        return Ok(format!(
            "{} は effort {asked} を受け付けないよ。選べるのは {}",
            shown(&model_ref(&model)),
            list.join("、")
        ));
    };
    update(config, &core.data_dir, |c| c.effort = Some(e))?;
    Ok(format!("effort を {} に変えたよ", e.as_str()))
}

fn model_ref(m: &ioti_router::Model) -> String {
    format!("{}/{}", m.provider, m.id)
}

/// Applies `change` to the shared settings and writes the new `model` and `effort` into `config.json`, keeping
/// the rest of the file. Nothing changes when the file cannot be written.
fn update(
    config: &Shared,
    dir: &std::path::Path,
    change: impl FnOnce(&mut Config),
) -> anyhow::Result<()> {
    let mut shared = config.write().unwrap();
    let mut next = shared.clone();
    change(&mut next);
    let path = Config::path(dir);
    let mut json: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&path)?)?;
    let object = json
        .as_object_mut()
        .ok_or_else(|| anyhow::anyhow!("{} is not an object", path.display()))?;
    object.insert("model".into(), next.model.clone().into());
    match next.effort {
        Some(e) => object.insert("effort".into(), serde_json::to_value(e)?),
        None => object.remove("effort"),
    };
    let tmp = path.with_extension("json.tmp");
    std::fs::write(&tmp, serde_json::to_vec_pretty(&json)?)?;
    std::fs::rename(&tmp, &path)?;
    *shared = next;
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;
    use std::path::Path;
    use std::sync::RwLock;

    use ioti_router::ScriptedLlm;

    use super::*;

    struct Rig {
        core: Arc<Core>,
        config: Shared,
        dir: tempfile::TempDir,
    }

    fn rig(config_json: &str) -> Rig {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(Config::path(dir.path()), config_json).unwrap();
        let catalog = Arc::new(Catalog::load(&dir.path().join("custom-models.json")).unwrap());
        let core = Core::open_in_memory(
            dir.path().to_path_buf(),
            Arc::new(ScriptedLlm::new([])),
            catalog,
        )
        .unwrap();
        let config = Arc::new(RwLock::new(Config::load(dir.path()).unwrap()));
        Rig { core, config, dir }
    }

    fn login(rig: &Rig, provider: &str) {
        rig.core.auth.set_api_key(provider, "x").unwrap();
    }

    /// What Discord's interaction comes to: the host command called by name with its option.
    async fn say(rig: &Rig, command: &str, option: Option<&str>) -> String {
        let cmd = commands(&rig.core.catalog, rig.config.clone())
            .into_iter()
            .find(|c| c.name == command)
            .unwrap();
        let options = option
            .map(|v| (cmd.options[0].name.clone(), v.to_string()))
            .into_iter()
            .collect::<HashMap<_, _>>();
        (cmd.run)(HostCall {
            core: rig.core.clone(),
            bot_id: 1,
            thread_id: 1,
            user_id: "u".into(),
            channel_id: "c".into(),
            guild_id: None,
            options,
            rest: ioti_discord::rest(&rig.core, 1),
        })
        .await
        .unwrap()
    }

    fn saved(dir: &Path) -> serde_json::Value {
        serde_json::from_str(&std::fs::read_to_string(Config::path(dir)).unwrap()).unwrap()
    }

    const CONFIG: &str =
        r#"{"model": "openai-codex/gpt-5.6-luna", "effort": "high", "default_channel": "9"}"#;

    #[tokio::test]
    async fn model_and_effort_are_saved_and_used_by_the_next_turn() {
        let rig = rig(CONFIG);
        login(&rig, "openai-codex");
        assert!(say(&rig, "model", Some("terra")).await.contains("terra"));
        assert!(say(&rig, "effort", Some("low")).await.contains("low"));
        let json = saved(rig.dir.path());
        assert_eq!(json["model"], "openai-codex/gpt-5.6-terra");
        assert_eq!(json["effort"], "low");
        assert_eq!(json["default_channel"], "9"); // the rest of the file is kept
        {
            let c = rig.config.read().unwrap();
            assert_eq!(
                (c.model.as_str(), c.effort),
                ("openai-codex/gpt-5.6-terra", Some(Effort::Low))
            );
        }
        // The turns read the same settings, so the next turn runs on them.
        let host = crate::host::Host { config: rig.config.clone() };
        let turn = ioti_core::Setup::turn(&host, &rig.core, 1).unwrap();
        assert_eq!((turn.model.as_str(), turn.effort), ("openai-codex/gpt-5.6-terra", Some(Effort::Low)));
        assert!(say(&rig, "model", None).await.contains("terra"));
        assert!(say(&rig, "effort", None).await.contains("low"));
    }

    #[tokio::test]
    async fn a_model_without_a_login_is_refused_with_the_login_to_run() {
        let rig = rig(CONFIG);
        login(&rig, "openai-codex");
        let answer = say(&rig, "model", Some("neon")).await;
        assert!(answer.contains("manami login antigravity-cli"), "{answer}");
        assert_eq!(
            rig.config.read().unwrap().model,
            "openai-codex/gpt-5.6-luna"
        );
        assert_eq!(saved(rig.dir.path())["model"], "openai-codex/gpt-5.6-luna");
        let rig = self::rig(CONFIG);
        assert!(
            say(&rig, "model", Some("terra"))
                .await
                .contains("manami login codex")
        );
    }

    #[tokio::test]
    async fn an_effort_the_new_model_does_not_serve_goes_back_to_its_default() {
        let rig = rig(r#"{"model": "openai-codex/gpt-5.6-luna", "effort": "max"}"#);
        login(&rig, "antigravity-cli");
        login(&rig, "openai-codex");
        // neon serves low..xhigh, and its default is high.
        let answer = say(&rig, "model", Some("neon")).await;
        assert!(
            answer.contains("max") && answer.contains("high"),
            "{answer}"
        );
        assert_eq!(rig.config.read().unwrap().effort, Some(Effort::High));
        assert_eq!(saved(rig.dir.path())["effort"], "high");
        // a served effort stays; hydrogen's default is medium, but high is served.
        say(&rig, "model", Some("hydrogen")).await;
        assert_eq!(rig.config.read().unwrap().effort, Some(Effort::High));
        // back to Codex: no catalog default, so medium.
        say(&rig, "effort", Some("xhigh")).await;
        say(&rig, "model", Some("luna")).await;
        assert_eq!(rig.config.read().unwrap().effort, Some(Effort::Xhigh));
        say(&rig, "effort", Some("max")).await;
        say(&rig, "model", Some("hydrogen")).await;
        assert_eq!(rig.config.read().unwrap().effort, Some(Effort::Medium));
    }

    #[tokio::test]
    async fn an_effort_the_current_model_does_not_serve_is_refused() {
        let rig = rig(r#"{"model": "antigravity-cli/gemini-4-neon", "effort": "low"}"#);
        let answer = say(&rig, "effort", Some("max")).await;
        assert!(answer.contains("受け付けない"), "{answer}");
        assert_eq!(rig.config.read().unwrap().effort, Some(Effort::Low));
        assert_eq!(saved(rig.dir.path())["effort"], "low");
    }

    #[test]
    fn the_commands_and_their_choices_match_the_catalog() {
        let rig = rig(CONFIG);
        register(&rig.core, rig.config.clone()).unwrap(); // ioti-discord takes both
        let cmds = commands(&rig.core.catalog, rig.config.clone());
        let names: Vec<_> = cmds.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["model", "effort"]);
        for c in &cmds {
            assert_eq!(c.options.len(), 1);
            assert!(
                !c.options[0].required,
                "no stage or role argument, and none is required"
            );
        }
        let values = |c: &HostCommand| {
            c.options[0]
                .choices
                .iter()
                .map(|c| c.1.clone())
                .collect::<Vec<_>>()
        };
        assert_eq!(values(&cmds[0]), ["luna", "terra", "hydrogen", "neon"]);
        for (name, model_ref, _) in MODELS {
            let m = rig
                .core
                .catalog
                .get(model_ref)
                .unwrap_or_else(|| panic!("{name}: {model_ref} is not in the catalog"));
            assert!(m.reasoning && m.provider == model_ref.split('/').next().unwrap());
            assert!(crate::host::PROVIDERS.contains(&m.provider.as_str()));
            for e in rig.core.catalog.efforts(&m) {
                assert!(
                    values(&cmds[1]).contains(&e.as_str().to_string()),
                    "{name}: {e:?}"
                );
            }
        }
        for v in values(&cmds[1]) {
            let e = Effort::parse(&v).unwrap();
            assert!(MODELS.iter().any(|m| {
                rig.core
                    .catalog
                    .efforts(&rig.core.catalog.get(m.1).unwrap())
                    .contains(&e)
            }));
        }
    }
}
