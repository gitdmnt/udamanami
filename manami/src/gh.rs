use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::sync::Arc;
use std::time::Duration;

use futures::future::BoxFuture;
use ioti_core::Core;
use ioti_core::agent::{Tool, ToolCx, ToolOutput};
use ioti_router::ToolDef;
use serde::Deserialize;
use serde_json::{Value, json};

pub fn register(core: &Arc<Core>) {
    core.tools.register(
        "gh",
        Arc::new(|_: &Arc<Core>, _: &ioti_core::tools::Turn<'_>| {
            Some(Arc::new(Gh) as Arc<dyn Tool>)
        }),
    );
}

struct Gh;

#[derive(Deserialize)]
struct Args {
    args: Vec<String>,
    cwd: Option<String>,
    timeout: Option<u64>,
}

fn validate(args: &[String]) -> anyhow::Result<()> {
    match args.first().map(String::as_str) {
        Some("gh") => {
            if args.iter().skip(1).any(|s| s == "auth" || s == "config") {
                anyhow::bail!("gh auth and gh config are not allowed");
            }
        }
        Some("git") => (),
        _ => anyhow::bail!("args must begin with gh or git"),
    }
    Ok(())
}

pub(crate) fn workdir(root: &Path, cwd: Option<&str>) -> anyhow::Result<(PathBuf, String)> {
    let root = root.canonicalize()?;
    let relative = Path::new(cwd.unwrap_or("."));
    if relative.is_absolute() {
        anyhow::bail!("cwd must be relative to the working directory");
    }
    let dir = root.join(relative).canonicalize()?;
    let suffix = dir
        .strip_prefix(&root)
        .map_err(|_| anyhow::anyhow!("cwd is outside the working directory"))?;
    if !dir.is_dir() {
        anyhow::bail!("cwd is not a directory");
    }
    let inside = Path::new("/work")
        .join(suffix)
        .to_string_lossy()
        .into_owned();
    Ok((root, inside))
}

fn token(path: &Path) -> anyhow::Result<String> {
    let value = std::fs::read_to_string(path).map_err(|e| {
        if e.kind() == std::io::ErrorKind::NotFound {
            anyhow::anyhow!("gh-token is missing")
        } else {
            anyhow::anyhow!("cannot read gh-token: {e}")
        }
    })?;
    let value = value.trim_end_matches(['\r', '\n']);
    if value.is_empty() || value.contains(['\r', '\n']) {
        anyhow::bail!("gh-token must contain one nonempty line");
    }
    Ok(value.to_owned())
}

fn podman_args(root: &Path, cwd: &str, name: &str, args: &[String]) -> Vec<String> {
    let mut result: Vec<String> = vec![
        "run".into(),
        "--rm".into(),
        format!("--name={name}"),
        "--read-only".into(),
        "--tmpfs=/tmp:rw,nosuid,nodev".into(),
        "--cap-drop=all".into(),
        "--memory=512m".into(),
        "--cpus=1".into(),
        "--pids-limit=256".into(),
        "--network=private".into(),
        format!("--volume={}:/work:rw", root.display()),
        format!("--workdir={cwd}"),
        "--env=HOME=/tmp".into(),
        "--env=GH_TOKEN".into(),
        "--env=GIT_CONFIG_COUNT=1".into(),
        "--env=GIT_CONFIG_KEY_0=credential.helper".into(),
        "--env=GIT_CONFIG_VALUE_0=!gh auth git-credential".into(),
        "localhost/manami-gh:latest".into(),
    ];
    result.extend_from_slice(args);
    result
}

impl Tool for Gh {
    fn def(&self) -> ToolDef {
        ToolDef { name: "gh".into(), description: "Run gh or git in a networked disposable container in the working directory. No shell or stdin.".into(), parameters: json!({"type":"object","properties":{"args":{"type":"array","items":{"type":"string"}},"cwd":{"type":"string","description":"Relative working directory"},"timeout":{"type":"integer","minimum":1,"maximum":600,"description":"Seconds, default 120"}},"required":["args"]}) }
    }
    fn call<'a>(&'a self, value: Value, cx: &'a ToolCx) -> BoxFuture<'a, ToolOutput> {
        Box::pin(async move {
            let args: Args = match serde_json::from_value(value) {
                Ok(a) => a,
                Err(_) => return ToolOutput::error("invalid gh arguments"),
            };
            if let Err(e) = validate(&args.args) {
                return ToolOutput::error(e.to_string());
            }
            let (root, cwd) = match workdir(&cx.cwd, args.cwd.as_deref()) {
                Ok(v) => v,
                Err(_) => {
                    return ToolOutput::error(
                        "invalid cwd: must be an existing directory inside the working directory",
                    );
                }
            };
            let home = match std::env::var_os("HOME") {
                Some(h) => PathBuf::from(h),
                None => return ToolOutput::error("cannot locate gh-token: HOME is unset"),
            };
            let token = match token(&home.join(".config/manami/gh-token")) {
                Ok(t) => t,
                Err(e) => return ToolOutput::error(e.to_string()),
            };
            let name = ioti_core::sandbox::new_name();
            let command_args = podman_args(&root, &cwd, &name, &args.args);
            if command_args.iter().any(|arg| arg.contains(&token)) {
                return ToolOutput::error("arguments contain the gh-token");
            }
            let _guard = ioti_core::sandbox::Guard {
                podman: "podman".into(),
                name: name.clone(),
            };
            let mut cmd = tokio::process::Command::new("podman");
            cmd.args(command_args)
                .env("GH_TOKEN", &token)
                .stdin(Stdio::null())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .kill_on_drop(true);
            let child = match cmd.spawn() {
                Ok(c) => c,
                Err(_) => return ToolOutput::error("cannot start podman"),
            };
            let timeout = args.timeout.unwrap_or(120).clamp(1, 600);
            let out = tokio::select! {
                out = child.wait_with_output() => out,
                _ = tokio::time::sleep(Duration::from_secs(timeout)) => return ToolOutput::error("gh command timed out"),
                _ = cx.cancel.cancelled() => return ToolOutput::error("gh command cancelled"),
            };
            let out = match out {
                Ok(o) => o,
                Err(_) => return ToolOutput::error("cannot read podman output"),
            };
            let text = format!(
                "{}\n[stderr]\n{}\n[exit code {}]",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr),
                out.status
                    .code()
                    .map_or_else(|| "unknown".into(), |n| n.to_string())
            );
            let text = redact(&text, &token);
            let text: String = text.chars().take(12000).collect();
            if out.status.success() {
                ToolOutput::text(text)
            } else {
                ToolOutput::error(text)
            }
        })
    }
}

fn redact(text: &str, token: &str) -> String {
    text.replace(token, "[REDACTED]")
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn validation_and_redaction() {
        let a = |s: &[&str]| s.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        assert!(validate(&a(&["bash"])).is_err());
        for command in [
            vec!["gh", "auth", "token"],
            vec!["gh", "auth", "status", "--show-token"],
            vec!["gh", "auth", "login"],
            vec!["gh", "config", "get", "x"],
        ] {
            assert!(validate(&a(&command)).is_err());
        }
        assert!(validate(&a(&["git", "status"])).is_ok());
        let secret = ["sample", "credential"].join("-");
        assert!(
            !podman_args(
                Path::new("/workdir"),
                "/work",
                "test",
                &a(&["gh", "repo", "list"])
            )
            .join(" ")
            .contains(&secret)
        );
        assert_eq!(
            redact(&format!("before {secret} after"), &secret),
            "before [REDACTED] after"
        );
    }
    #[test]
    fn missing_token_and_cwd() {
        let tmp = tempfile::tempdir().unwrap();
        assert!(
            token(&tmp.path().join("missing"))
                .unwrap_err()
                .to_string()
                .contains("gh-token")
        );
        assert!(workdir(tmp.path(), Some("..")).is_err());
        assert!(workdir(tmp.path(), Some("/tmp")).is_err());
        assert!(workdir(tmp.path(), Some(".")).is_ok());
    }
}
