//! Discord model and effort settings for conversations and task roles.

use std::sync::Arc;

use futures::future::BoxFuture;
use ioti_core::Core;
use ioti_discord::{HostCall, HostCommand, HostOption};
use ioti_router::{Catalog, Effort, thinking};

use crate::host::{Config, Shared};

/// The names `/model` offers, the router's model they stand for, and the `manami login` of its provider.
const MODELS: [(&str, &str, &str); 7] = [
    ("luna", "openai-codex/gpt-5.6-luna", "codex"),
    ("terra", "openai-codex/gpt-5.6-terra", "codex"),
    (
        "hydrogen",
        "antigravity-cli/gemini-4-hydrogen",
        "antigravity-cli",
    ),
    ("neon", "antigravity-cli/gemini-4-neon", "antigravity-cli"),
    ("helium", "antigravity-cli/gemini-helium", "antigravity-cli"),
    ("sonnet", "anthropic/claude-sonnet-5-5", "anthropic"),
    ("haiku", "anthropic/claude-haiku-5-5", "anthropic"),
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
        .take(5)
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
    let choices = ["本体", "code", "smol"]
        .into_iter()
        .map(|name| (name.to_string(), name.to_string()))
        .collect();
    let c = config.clone();
    let mut model_command = command(
        "model",
        "まなみのモデルを変える",
        "target",
        "どのモデルを変えるか",
        choices,
        move |call| {
            let c = c.clone();
            Box::pin(async move { model(&c, &call.core, call.options.get("target"), call.options.get("model")) })
        },
    );
    model_command.options.push(HostOption { name: "model".into(), description: "どのモデルにするか".into(), required: false, choices: MODELS.iter().map(|m| (m.0.into(), m.0.into())).collect(), ..Default::default() });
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

fn model(config: &Shared, core: &Core, target: Option<&String>, requested: Option<&String>) -> anyhow::Result<String> {
    let Some(target) = target else {
        anyhow::ensure!(requested.is_none(), "対象を指定してね");
        let c = config.read().unwrap();
        let role = |name: &str| c.roles.get(name).and_then(|r| r.model.as_deref()).map(shown).unwrap_or("会話のモデルを引き継ぐ");
        return Ok(format!("いまのモデルは {} だよ\ncode: {}\nsmol: {}", shown(&c.model), role("code"), role("smol")));
    };
    anyhow::ensure!(["本体", "code", "smol"].contains(&target.as_str()), "`{target}` という対象は無いよ");
    let requested = requested.ok_or_else(|| anyhow::anyhow!("モデルを指定してね"))?;
    let &(_, model_ref, login) = MODELS.iter().find(|m| m.0 == requested).ok_or_else(|| anyhow::anyhow!("`{requested}` というモデルは無いよ"))?;
    let model = core.catalog.get(model_ref).ok_or_else(|| anyhow::anyhow!("`{model_ref}` がカタログに無いよ"))?;
    anyhow::ensure!(crate::host::PROVIDERS.contains(&model.provider.as_str()), "`{}` は使えないプロバイダーだよ", model.provider);
    if !core.auth.has_credentials(&model) {
        return Ok(format!("{} のログインがまだだから選べないよ。サーバーで `manami login {login}` を実行して、サービスを再起動してね", model.provider));
    }
    if target != "本体" {
        update(config, &core.data_dir, |c| c.roles.entry(target.clone()).or_default().model = Some(model_ref.to_string()))?;
        return Ok(format!("{target} のモデルを {requested} に変えたよ"));
    }
    let name = shown(model_ref);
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

/// Saves changed settings and updates the shared configuration.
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
    if let Some(roles) = object.get_mut("roles").and_then(serde_json::Value::as_object_mut) {
        for name in ["code", "smol"] {
            if let Some(spec) = next.roles.get(name) {
                roles.insert(name.into(), serde_json::to_value(spec)?);
            }
        }
    } else if next.roles.contains_key("code") || next.roles.contains_key("smol") {
        object.insert("roles".into(), serde_json::to_value(&next.roles)?);
    }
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
        let options = match (command, option) {
            ("model", Some(v)) => HashMap::from([("target".into(), "本体".into()), ("model".into(), v.into())]),
            (_, Some(v)) => HashMap::from([(cmd.options[0].name.clone(), v.to_string())]),
            (_, None) => HashMap::new(),
        };
        (cmd.run)(HostCall::new(
            rig.core.clone(),
            1,
            1,
            "u".into(),
            "c".into(),
            None,
            options,
            ioti_discord::rest(&rig.core, 1),
        ))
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
    fn role_models_are_validated_saved_and_displayed() {
        let rig = rig(r#"{"model":"openai-codex/gpt-5.6-luna","effort":"high","roles":{"judge":{"model":"openai-codex/gpt-5.6-terra"}}}"#);
        let reference = "openai-codex/gpt-5.6-terra".to_string();
        let requested = "terra".to_string();
        let code = "code".to_string();
        let smol = "smol".to_string();
        assert!(model(&rig.config, &rig.core, Some(&code), Some(&requested)).unwrap().contains("ログイン"));
        assert!(model(&rig.config, &rig.core, Some(&code), Some(&"missing/model".into())).is_err());
        assert!(model(&rig.config, &rig.core, None, Some(&requested)).is_err());
        assert!(model(&rig.config, &rig.core, Some(&code), Some(&reference)).is_err());
        assert!(model(&rig.config, &rig.core, Some(&"本体".into()), Some(&"missing/model".into())).is_err());
        login(&rig, "openai-codex");
        for role in [&code, &smol] {
            model(&rig.config, &rig.core, Some(role), Some(&requested)).unwrap();
        }
        let json = saved(rig.dir.path());
        assert_eq!(json["roles"]["judge"]["model"], reference);
        assert_eq!(json["roles"]["code"]["model"], reference);
        assert_eq!(json["roles"]["smol"]["model"], reference);
        assert_eq!(json["effort"], "high");
        assert_eq!(json["model"], "openai-codex/gpt-5.6-luna");
        model(&rig.config, &rig.core, Some(&"本体".into()), Some(&requested)).unwrap();
        let json = saved(rig.dir.path());
        assert_eq!(json["model"], reference);
        assert_eq!(json["roles"]["judge"]["model"], reference);
        assert_eq!(json["effort"], "high");
        let display = model(&rig.config, &rig.core, None, None).unwrap();
        assert!(display.contains("terra") && display.contains("code: terra") && display.contains("smol: terra"));
    }

    #[test]
    fn every_target_accepts_every_model_and_missing_catalog_entries_are_rejected() {
        let rig = rig(CONFIG);
        for provider in ["openai-codex", "antigravity-cli", "anthropic"] {
            login(&rig, provider);
        }
        for target in ["本体", "code", "smol"] {
            for (name, reference, _) in MODELS {
                model(&rig.config, &rig.core, Some(&target.into()), Some(&name.into())).unwrap();
                let json = saved(rig.dir.path());
                let actual = if target == "本体" { &json["model"] } else { &json["roles"][target]["model"] };
                assert_eq!(actual, reference);
            }
        }
        let empty_core = Core::open_in_memory(rig.dir.path().to_path_buf(), Arc::new(ScriptedLlm::new([])), Arc::new(Catalog::from_models(vec![]))).unwrap();
        let error = model(&rig.config, &empty_core, Some(&"本体".into()), Some(&"luna".into())).unwrap_err();
        assert!(error.to_string().contains("カタログに無い"));
    }

    #[test]
    fn the_commands_and_their_choices_match_the_catalog() {
        let rig = rig(CONFIG);
        register(&rig.core, rig.config.clone()).unwrap(); // ioti-discord takes both
        let cmds = commands(&rig.core.catalog, rig.config.clone());
        let names: Vec<_> = cmds.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["model", "effort"]);
        assert_eq!(cmds[0].options.len(), 2);
        assert_eq!(cmds[1].options.len(), 1);
        assert!(cmds.iter().flat_map(|c| &c.options).all(|o| !o.required));
        let values = |c: &HostCommand| {
            c.options[0]
                .choices
                .iter()
                .map(|c| c.1.clone())
                .collect::<Vec<_>>()
        };
        assert_eq!(values(&cmds[0]), ["本体", "code", "smol"]);
        assert_eq!(cmds[0].options[1].name, "model");
        assert_eq!(cmds[0].options[1].choices.iter().map(|c| c.1.as_str()).collect::<Vec<_>>(), ["luna", "terra", "hydrogen", "neon", "helium", "sonnet", "haiku"]);
        for (name, model_ref, _) in MODELS {
            let m = rig
                .core
                .catalog
                .get(model_ref)
                .unwrap_or_else(|| panic!("{name}: {model_ref} is not in the catalog"));
            assert!(m.reasoning && m.provider == model_ref.split('/').next().unwrap());
            assert!(crate::host::PROVIDERS.contains(&m.provider.as_str()));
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
