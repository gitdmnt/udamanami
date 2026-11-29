use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::Path;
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
        "cargo",
        Arc::new(|_: &Arc<Core>, _: &ioti_core::tools::Turn<'_>| {
            Some(Arc::new(Cargo) as Arc<dyn Tool>)
        }),
    );
}

struct Cargo;

#[derive(Deserialize)]
struct Args {
    args: Vec<String>,
    cwd: Option<String>,
    timeout: Option<u64>,
}

fn podman_args(root: &Path, cwd: &str, name: &str, args: &[String]) -> Vec<String> {
    let mut hash = DefaultHasher::new();
    root.hash(&mut hash);
    let mut result = vec![
        "run".into(),
        "--rm".into(),
        format!("--name={name}"),
        "--read-only".into(),
        "--tmpfs=/tmp:rw,nosuid,nodev".into(),
        "--cap-drop=all".into(),
        "--security-opt=no-new-privileges".into(),
        "--network=private".into(),
        format!("--volume={}:/work:rw", root.display()),
        "--volume=manami-agent-cargo-registry:/usr/local/cargo/registry:rw".into(),
        "--volume=manami-agent-cargo-git:/usr/local/cargo/git:rw".into(),
        "--volume=manami-agent-cargo-target:/cache:rw".into(),
        format!("--env=CARGO_TARGET_DIR=/cache/{:016x}", hash.finish()),
        "--env=HOME=/tmp".into(),
        format!("--workdir={cwd}"),
        "docker.io/library/rust:1-trixie".into(),
        "cargo".into(),
    ];
    result.extend_from_slice(args);
    result
}

impl Tool for Cargo {
    fn def(&self) -> ToolDef {
        ToolDef { name: "cargo".into(), description: "Run cargo in a networked disposable container in the working directory. Pass cargo arguments without the cargo executable; no shell or stdin.".into(), parameters: json!({"type":"object","properties":{"args":{"type":"array","items":{"type":"string"}},"cwd":{"type":"string","description":"Relative working directory"},"timeout":{"type":"integer","minimum":1,"description":"Optional timeout in seconds"}},"required":["args"]}) }
    }

    fn call<'a>(&'a self, value: Value, cx: &'a ToolCx) -> BoxFuture<'a, ToolOutput> {
        Box::pin(async move {
            let args: Args = match serde_json::from_value(value) {
                Ok(a) => a,
                Err(_) => return ToolOutput::error("invalid cargo arguments"),
            };
            let (root, cwd) = match crate::gh::workdir(&cx.cwd, args.cwd.as_deref()) {
                Ok(v) => v,
                Err(_) => {
                    return ToolOutput::error(
                        "invalid cwd: must be an existing directory inside the working directory",
                    );
                }
            };
            let name = ioti_core::sandbox::new_name();
            let _guard = ioti_core::sandbox::Guard {
                podman: "podman".into(),
                name: name.clone(),
            };
            let mut cmd = tokio::process::Command::new("podman");
            cmd.args(podman_args(&root, &cwd, &name, &args.args))
                .stdin(Stdio::null())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .kill_on_drop(true);
            let child = match cmd.spawn() {
                Ok(c) => c,
                Err(_) => return ToolOutput::error("cannot start podman"),
            };
            let out = tokio::select! {
                out = child.wait_with_output() => out,
                _ = async { match args.timeout { Some(t) => tokio::time::sleep(Duration::from_secs(t)).await, None => std::future::pending().await } } => return ToolOutput::error("cargo command timed out"),
                _ = cx.cancel.cancelled() => return ToolOutput::error("cargo command cancelled"),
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
            if out.status.success() {
                ToolOutput::text(text)
            } else {
                ToolOutput::error(text)
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn container_arguments() {
        let args = podman_args(Path::new("/repo"), "/work/sub", "test", &["test".into()]);
        assert!(args.contains(&"--network=private".into()));
        assert!(args.contains(&"--volume=/repo:/work:rw".into()));
        assert!(args.contains(&"--workdir=/work/sub".into()));
        assert!(
            args.contains(
                &"--volume=manami-agent-cargo-registry:/usr/local/cargo/registry:rw".into()
            )
        );
        assert_eq!(&args[args.len() - 2..], ["cargo", "test"]);
        assert!(!args.iter().any(|a| a.contains("GH_TOKEN")));
        let other = podman_args(Path::new("/other"), "/work/sub", "test", &["test".into()]);
        let target = |args: Vec<String>| {
            args.into_iter()
                .find(|a| a.starts_with("--env=CARGO_TARGET_DIR="))
                .unwrap()
        };
        assert_ne!(target(args), target(other));
    }
}
