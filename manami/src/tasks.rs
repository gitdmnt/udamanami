use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use futures::{FutureExt, future::BoxFuture};
use ioti_core::agent::{self, Attribution, LoopParams, Tool, ToolCx, ToolOutput};
use ioti_core::tools::{Action, ToolGroup};
use ioti_core::{Core, platform, thread};
use ioti_router::{Content, Context, Message, StopReason, StreamOptions, SystemBlock, ToolDef};
use rusqlite::{OptionalExtension, params};
use serde::Serialize;
use serde_json::{Value, json};
use tokio::sync::mpsc;
use tokio_util::sync::CancellationToken;

use crate::host::BOT;

/// The actions of the `task` group, in the order of `NAMES`, and their lines in its description.
const ACTIONS: [(&str, &str); 5] = [
    (
        "create",
        "Delegate substantial work to a background agent. Its result reaches this channel and you by itself.",
    ),
    ("list", "List background tasks created in this conversation."),
    ("get", "Get the status and result of a background task."),
    (
        "message",
        "Send a follow-up instruction to a background task: a running one reads it next, a finished one resumes.",
    ),
    ("cancel", "Cancel a running background task."),
];
const NAMES: [&str; 5] = [
    "task_create",
    "task_list",
    "task_get",
    "task_message",
    "task_cancel",
];
const AGENT_TOOLS: [&str; 10] = [
    "read",
    "write",
    "edit",
    "grep",
    "glob",
    "bash",
    "cargo",
    "gh",
    "web_fetch",
    "web_search",
];

/// A running task: its cancel token, and the queue of follow-up messages it reads after each agent run.
struct Live {
    cancel: CancellationToken,
    inbox: mpsc::UnboundedSender<String>,
}

type Running = Arc<Mutex<HashMap<i64, Live>>>;

#[derive(Serialize)]
struct Task {
    id: i64,
    thread_id: i64,
    request: String,
    status: String,
    result: Option<String>,
    created_at: i64,
    finished_at: Option<i64>,
}

fn row(r: &rusqlite::Row<'_>) -> rusqlite::Result<Task> {
    Ok(Task {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        request: r.get(2)?,
        status: r.get(3)?,
        result: r.get(4)?,
        created_at: r.get(5)?,
        finished_at: r.get(6)?,
    })
}

pub fn recover(core: &Core) -> anyhow::Result<()> {
    core.db.with(|c| {
        let exists: bool = c.query_row("SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'manami_tasks')", [], |r| r.get(0))?;
        if exists {
            c.execute("UPDATE manami_tasks SET status = 'failed', result = 'Interrupted by restart', finished_at = ?1 WHERE status = 'running'", [ioti_core::now_ms()])?;
        }
        Ok(())
    })
}

pub fn register(core: &Arc<Core>) -> anyhow::Result<()> {
    migrate_task_dirs(&core.data_dir);
    crate::cargo::register(core);
    crate::gh::register(core);
    core.db.with(|c| {
        c.execute_batch(
            "CREATE TABLE IF NOT EXISTS manami_tasks (
            id INTEGER PRIMARY KEY, owner_thread INTEGER NOT NULL, thread_id INTEGER NOT NULL,
            request TEXT NOT NULL, status TEXT NOT NULL, result TEXT,
            created_at INTEGER NOT NULL, finished_at INTEGER
        );",
        )?;
        Ok(())
    })?;
    let running: Running = Arc::default();
    // A list may allow the group by its actions or by their tool names (`task_create`, ...).
    let members = (ACTIONS.iter())
        .flat_map(|(a, _)| [a.to_string(), format!("task_{a}")])
        .collect();
    core.tools.register_group(
        "task",
        members,
        Arc::new(
            move |core: &Arc<Core>,
                  turn: &ioti_core::tools::Turn<'_>|
                  -> Option<Arc<dyn Tool>> {
                let actions = (ACTIONS.iter())
                    .zip(NAMES)
                    .map(|(&(action, summary), name)| Action {
                        action,
                        summary,
                        tool: Arc::new(TaskTool {
                            name,
                            core: core.clone(),
                            owner: turn.thread_id,
                            channel: turn.channel.cloned(),
                            running: running.clone(),
                        }),
                    })
                    .collect();
                Some(Arc::new(ToolGroup::new(
                    "task",
                    "Background tasks: agents that carry out a request in their own conversation.",
                    actions,
                )))
            },
        ),
    );
    // `/tool add` takes only registered names, not the members of a group, so the old names are registered as
    // tools no turn gets: lists may name them, and the group above narrows to them.
    for name in NAMES {
        core.tools.register(
            name,
            Arc::new(|_: &Arc<Core>, _: &ioti_core::tools::Turn<'_>| -> Option<Arc<dyn Tool>> { None }),
        );
    }
    Ok(())
}

struct TaskTool {
    name: &'static str,
    core: Arc<Core>,
    owner: i64,
    channel: Option<thread::Channel>,
    running: Running,
}

/// What a task's agent runs with, besides its messages.
struct Job {
    id: i64,
    thread_id: i64,
    owner: i64,
    /// The platform and channel its result goes to.
    target: (String, String),
    workspace: PathBuf,
    model: ioti_router::Model,
    effort: Option<ioti_router::Effort>,
}

impl Tool for TaskTool {
    fn def(&self) -> ToolDef {
        let (description, parameters) = match self.name {
            "task_create" => (
                "Delegate substantial work to a background agent. Its result is sent to this channel automatically, and you get it as a system notice. On that notice, do not summarize or report the result again: only do the follow-up work it calls for, or answer with only <no-reply/>.",
                json!({"type":"object","properties":{"request":{"type":"string","description":"Complete instructions for the agent, including any context it needs."},"role":{"type":"string","description":"Agent role. Defaults to code.","enum":["code","smol"]},"effort":{"type":"string","description":"Reasoning effort. Defaults to the current conversation's effort.","enum":ioti_router::Effort::ALL.map(|e| e.as_str())}},"required":["request"]}),
            ),
            "task_list" => (
                "List background tasks created in this conversation.",
                json!({"type":"object","properties":{}}),
            ),
            "task_get" => (
                "Get the status and result of a background task in this conversation.",
                json!({"type":"object","properties":{"id":{"type":"integer"}},"required":["id"]}),
            ),
            "task_message" => (
                "Send a follow-up instruction to a background task in this conversation. A running task reads it after its current work; a finished, failed or cancelled task resumes with its history, and its new result is sent and noticed like the first.",
                json!({"type":"object","properties":{"id":{"type":"integer"},"message":{"type":"string","description":"The instruction, including any context the agent needs."}},"required":["id","message"]}),
            ),
            _ => (
                "Cancel a running background task in this conversation.",
                json!({"type":"object","properties":{"id":{"type":"integer"}},"required":["id"]}),
            ),
        };
        ToolDef {
            name: self.name.into(),
            description: description.into(),
            parameters,
        }
    }

    fn call<'a>(&'a self, args: Value, _cx: &'a ToolCx) -> BoxFuture<'a, ToolOutput> {
        Box::pin(async move {
            match self.execute(args) {
                Ok(value) => ToolOutput::text(value.to_string()),
                Err(e) => ToolOutput::error(format!("{e:#}")),
            }
        })
    }
}

fn user(text: &str) -> Message {
    Message::User {
        content: vec![Content::Text { text: text.into() }],
        timestamp: ioti_core::now_ms(),
    }
}

impl TaskTool {
    fn execute(&self, args: Value) -> anyhow::Result<Value> {
        match self.name {
            "task_create" => {
                let request = args
                    .get("request")
                    .and_then(Value::as_str)
                    .filter(|s| !s.trim().is_empty())
                    .ok_or_else(|| anyhow::anyhow!("request must be a nonempty string"))?;
                let target = self.target()?;
                let (workspace, model, effort) = self.agent(&args)?;
                let thread_id = thread::create(&self.core, None)?;
                let msg = user(request);
                thread::append_input(&self.core, thread_id, &msg, "system")?;
                let id = self.core.db.with(|c| {
                    c.execute("INSERT INTO manami_tasks (owner_thread, thread_id, request, status, created_at) VALUES (?1, ?2, ?3, 'running', ?4)", params![self.owner, thread_id, request, ioti_core::now_ms()])?;
                    Ok(c.last_insert_rowid())
                })?;
                let job = Job {
                    id,
                    thread_id,
                    owner: self.owner,
                    target,
                    workspace,
                    model,
                    effort,
                };
                self.start(&mut self.running.lock().unwrap(), job, vec![msg]);
                Ok(json!({"id": id, "status": "running"}))
            }
            "task_list" => {
                let tasks = self.core.db.with(|c| {
                    let mut q = c.prepare("SELECT id, thread_id, request, status, result, created_at, finished_at FROM manami_tasks WHERE owner_thread = ?1 ORDER BY id DESC")?;
                    let tasks = q.query_map([self.owner], row)?.collect::<Result<Vec<_>, _>>()?;
                    Ok(tasks)
                })?;
                Ok(json!(tasks))
            }
            "task_message" => {
                let id = args
                    .get("id")
                    .and_then(Value::as_i64)
                    .ok_or_else(|| anyhow::anyhow!("id must be an integer"))?;
                let message = args
                    .get("message")
                    .and_then(Value::as_str)
                    .filter(|s| !s.trim().is_empty())
                    .ok_or_else(|| anyhow::anyhow!("message must be a nonempty string"))?;
                // Held while the status is read and changed: a running task ends under this lock too (`settle`),
                // so a message is either queued before it ends or resumes it after.
                let mut running = self.running.lock().unwrap();
                let (thread_id, status): (i64, String) = self.core.db.with(|c| Ok(c.query_row("SELECT thread_id, status FROM manami_tasks WHERE id = ?1 AND owner_thread = ?2", params![id, self.owner], |r| Ok((r.get(0)?, r.get(1)?))).optional()?))?.ok_or_else(|| anyhow::anyhow!("task not found"))?;
                if status == "running" {
                    let live = running
                        .get(&id)
                        .ok_or_else(|| anyhow::anyhow!("task is not running in this process"))?;
                    live.inbox
                        .send(message.into())
                        .map_err(|_| anyhow::anyhow!("task is ending; send the message again"))?;
                    return Ok(json!({"id": id, "status": "running", "queued": true}));
                }
                // A cancelled task stays here until its agent stops.
                anyhow::ensure!(
                    !running.contains_key(&id),
                    "task is still stopping; send the message again shortly"
                );
                let target = self.target()?;
                let (workspace, model, effort) = self.agent(&json!({}))?;
                thread::append_input(&self.core, thread_id, &user(message), "system")?;
                self.core.db.with(|c| Ok(c.execute("UPDATE manami_tasks SET status = 'running', finished_at = NULL WHERE id = ?1", [id])?))?;
                let (_, messages) = thread::load_live(&self.core, thread_id)?;
                let job = Job {
                    id,
                    thread_id,
                    owner: self.owner,
                    target,
                    workspace,
                    model,
                    effort,
                };
                self.start(&mut running, job, messages);
                Ok(json!({"id": id, "status": "running", "resumed": true}))
            }
            "task_get" | "task_cancel" => {
                let id = args
                    .get("id")
                    .and_then(Value::as_i64)
                    .ok_or_else(|| anyhow::anyhow!("id must be an integer"))?;
                if self.name == "task_cancel" {
                    let running = self.running.lock().unwrap();
                    let changed = self.core.db.with(|c| Ok(c.execute("UPDATE manami_tasks SET status = 'cancelled', finished_at = ?1 WHERE id = ?2 AND owner_thread = ?3 AND status = 'running'", params![ioti_core::now_ms(), id, self.owner])?))?;
                    if changed == 0 {
                        anyhow::bail!("task not found or not running");
                    }
                    if let Some(live) = running.get(&id) {
                        live.cancel.cancel();
                    }
                }
                let task = self.core.db.with(|c| Ok(c.query_row("SELECT id, thread_id, request, status, result, created_at, finished_at FROM manami_tasks WHERE id = ?1 AND owner_thread = ?2", params![id, self.owner], row).optional()?))?.ok_or_else(|| anyhow::anyhow!("task not found"))?;
                Ok(json!(task))
            }
            _ => unreachable!(),
        }
    }

    /// The platform and channel a task's result goes to: this channel, else the main one.
    fn target(&self) -> anyhow::Result<(String, String)> {
        self.channel
            .as_ref()
            .map(|c| (c.platform.clone(), c.address.clone()))
            .or_else(|| platform::main_reply_to(&self.core, BOT).map(|t| (t.platform, t.channel)))
            .ok_or_else(|| anyhow::anyhow!("no channel to send the result to"))
    }

    /// The workspace, model and effort of a task's agent, from `role` and `effort` in `args`.
    fn agent(
        &self,
        args: &Value,
    ) -> anyhow::Result<(PathBuf, ioti_router::Model, Option<ioti_router::Effort>)> {
        let setup = self.core.turn_setup(self.owner)?;
        let role = match args.get("role") {
            None => "code",
            Some(Value::String(role)) if role == "code" || role == "smol" => role.as_str(),
            _ => anyhow::bail!("invalid role; available values: code, smol"),
        };
        let model_name = setup
            .roles
            .get(role)
            .and_then(|r| r.model.as_deref())
            .unwrap_or(&setup.model);
        let model =
            self.core.catalog.get(model_name).ok_or_else(|| {
                anyhow::anyhow!("unknown model `{model_name}` for role `{role}`")
            })?;
        let effort = match args.get("effort") {
            Some(value) => Some(
                value
                    .as_str()
                    .and_then(ioti_router::Effort::parse)
                    .ok_or_else(|| {
                        anyhow::anyhow!(
                            "invalid effort; available values: {}",
                            ioti_router::Effort::ALL.map(|e| e.as_str()).join(", ")
                        )
                    })?,
            ),
            None => setup.effort,
        };
        Ok((setup.cwd.clone(), model, effort))
    }

    /// Runs `job` in the background from `messages`, as an entry of `running` (locked by the caller).
    fn start(&self, running: &mut HashMap<i64, Live>, job: Job, messages: Vec<Message>) {
        let cancel = CancellationToken::new();
        let (inbox, queue) = mpsc::unbounded_channel();
        running.insert(
            job.id,
            Live {
                cancel: cancel.clone(),
                inbox,
            },
        );
        let core = self.core.clone();
        let running = self.running.clone();
        self.core
            .spawn(drive(core, running, job, messages, cancel, queue));
    }
}

/// How an agent run of a task ended.
enum Settled {
    /// A message queued while it ran: the agent goes on with it.
    Next(String),
    /// The task ended; true when its row changed (it was not cancelled meanwhile).
    Ended(bool),
}

/// Ends task `id` with `status` and `text`, unless it is done, not cancelled, and a message was queued while the
/// agent ran. Under the lock of `running`, which `task_message` holds too, so no message is left in the queue.
fn settle(
    core: &Core,
    running: &Running,
    queue: &mut mpsc::UnboundedReceiver<String>,
    id: i64,
    status: &str,
    text: &str,
) -> anyhow::Result<Settled> {
    let mut running = running.lock().unwrap();
    let cancelled = running.get(&id).is_none_or(|l| l.cancel.is_cancelled());
    if status == "done"
        && !cancelled
        && let Ok(next) = queue.try_recv()
    {
        return Ok(Settled::Next(next));
    }
    running.remove(&id);
    let changed = core.db.with(|c| Ok(c.execute("UPDATE manami_tasks SET status = ?1, result = ?2, finished_at = ?3 WHERE id = ?4 AND status = 'running'", params![status, text, ioti_core::now_ms(), id])?))?;
    Ok(Settled::Ended(changed == 1))
}

/// Runs a task's agent until it ends, then sends the result to its channel and notices its owner.
async fn drive(
    core: Arc<Core>,
    running: Running,
    job: Job,
    mut messages: Vec<Message>,
    cancel: CancellationToken,
    mut queue: mpsc::UnboundedReceiver<String>,
) {
    let id = job.id;
    let (status, text) = loop {
        let result = std::panic::AssertUnwindSafe(run(&core, &job, &mut messages, &cancel))
            .catch_unwind()
            .await
            .unwrap_or_else(|_| Err(anyhow::anyhow!("agent panicked")));
        let (status, text) = match result {
            Ok(text) => ("done", text),
            Err(e) => ("failed", format!("{e:#}")),
        };
        match settle(&core, &running, &mut queue, id, status, &text) {
            Ok(Settled::Next(next)) => {
                let msg = user(&next);
                if let Err(e) = thread::append_input(&core, job.thread_id, &msg, "system") {
                    tracing::error!("task {id} follow-up message: {e:#}");
                }
                messages.push(msg);
            }
            Ok(Settled::Ended(true)) => break (status, text),
            Ok(Settled::Ended(false)) => return,
            Err(e) => {
                tracing::error!("task {id} completion: {e:#}");
                return;
            }
        }
    };
    let (platform_name, channel) = job.target;
    let address = platform::Address {
        channel,
        reply_to: None,
    };
    let message = format!("タスク #{id}（{status}）\n{text}");
    if let Err(e) = platform::send_text(&core, BOT, &platform_name, &address, &message).await {
        tracing::error!("task {id} result delivery: {e:#}");
    }
    let notify = format!(
        "Background task #{id} finished ({status}). Its result below has already been sent to the chat automatically, so do not summarize, repeat or report it to the user. If it calls for follow-up work, do it quietly. If there is nothing to do, answer with only {} so nothing is sent to the chat.\n\nResult:\n{text}",
        ioti_core::channel::NO_REPLY
    );
    if let Err(e) = ioti_core::turns::enqueue(&core, job.owner, notify, None, 0) {
        tracing::error!("task {id} notice to thread {}: {e:#}", job.owner);
    }
}

/// Where task `id` works: `tasks/<id>` inside the requesting agent's workspace (`TurnSetup::cwd`, `<data>/work`).
/// It must stay inside that workspace: the file tools of the requester cannot leave it, so a task directory
/// beside the workspace (`<data>/tasks/<id>`, where tasks used to run) is invisible to the requester.
fn task_dir(workspace: &Path, id: i64) -> PathBuf {
    workspace.join("tasks").join(id.to_string())
}

/// Moves the task directories of the old layout (`<data>/tasks/<id>`) into the workspace (`<data>/work/tasks/<id>`),
/// so that the files of earlier tasks become visible to the requester. A directory that already exists at the
/// destination is left alone.
fn migrate_task_dirs(data_dir: &Path) {
    let old = data_dir.join("tasks");
    let Ok(entries) = std::fs::read_dir(&old) else { return };
    let new = data_dir.join("work").join("tasks");
    for entry in entries.flatten() {
        let Some(id) = entry.file_name().to_str().and_then(|n| n.parse::<i64>().ok()) else { continue };
        let to = new.join(id.to_string());
        if to.exists() {
            continue;
        }
        let moved = std::fs::create_dir_all(&new).and_then(|()| std::fs::rename(entry.path(), &to));
        match moved {
            Ok(()) => tracing::info!("moved task directory {} to {}", entry.path().display(), to.display()),
            Err(e) => tracing::warn!("moving task directory {}: {e}", entry.path().display()),
        }
    }
    // Only succeeds when empty.
    let _ = std::fs::remove_dir(&old);
}

fn system_prompt(id: i64, cwd: &Path, data_dir: &Path) -> String {
    format!(
        "You are a background agent. Carry out the request and report the result. Decide which repository to use from the request. Do not ask for user input.\n\n\
         Your working directory is {cwd}. Relative paths resolve against it, and the file tools cannot leave it, except for {skills}. \
         The agent that asked for this task sees your working directory as `tasks/{id}/` in its own workspace. \
         A file you write anywhere else under the data directory, or in a directory you did not create there, is invisible to it.\n\
         A skill is a directory with a `SKILL.md`. One written under your working directory (for example `skills/<name>/`) is not loaded by anyone. \
         To make a skill available to every agent, write it at the absolute path {skills}/<name>/SKILL.md.\n\
         End your report with the path of every file you created or changed, as `tasks/{id}/...` for files in your working directory and as an absolute path for the others.\n\
         `bash` runs in a sandbox: `/work` is your working directory, `/parent-work` is the asking agent's workspace (read-only; files the user attached are in `/parent-work/.user_uploaded/`), \
         `/skills` and `/mcp` are writable ({skills} is `/skills` there), `/skills-bundled` and `/tool-outputs` are read-only.",
        cwd = cwd.display(),
        skills = data_dir.join("skills").display(),
    )
}

/// One agent run of `job` over `messages`, which it extends with the run's messages. Returns the last answer.
async fn run(
    core: &Arc<Core>,
    job: &Job,
    messages: &mut Vec<Message>,
    cancel: &CancellationToken,
) -> anyhow::Result<String> {
    let (id, thread_id) = (job.id, job.thread_id);
    let cwd = task_dir(&job.workspace, id);
    std::fs::create_dir_all(&cwd)?;
    let turn = ioti_core::tools::Turn {
        thread_id,
        channel: None,
        speakers: &[],
    };
    let tools: Vec<_> = AGENT_TOOLS
        .iter()
        .map(|name| {
            core.tools
                .make(name, core, &turn)
                .ok_or_else(|| anyhow::anyhow!("missing tool {name}"))
        })
        .collect::<anyhow::Result<_>>()?;
    let mut ctx = Context { system: vec![SystemBlock { text: system_prompt(id, &cwd, &core.data_dir), cache: None }], messages: std::mem::take(messages), tools: agent::tool_defs(&tools) };
    let params = LoopParams {
        llm: core.llm.clone(),
        model: job.model.clone(),
        tools,
        opts: StreamOptions {
            session_id: Some(format!("thread-{thread_id}")),
            reasoning: job.effort,
            ..Default::default()
        },
        max_steps: 200,
        tool_cx: ToolCx {
            thread_id,
            cwd,
            cancel: cancel.clone(),
            spill_dir: None,
            model: None,
        },
        attribution: Attribution {
            thread_kind: "task".into(),
            scope: None,
        },
        slot: None,
    };
    let stop = agent::run(core, thread_id, &mut ctx, &params).await;
    *messages = ctx.messages;
    let stop = stop?;
    anyhow::ensure!(stop == StopReason::Stop, "agent stopped with {stop:?}");
    let result = messages
        .iter()
        .rev()
        .find_map(|m| match m {
            Message::Assistant { content, .. } => Some(
                content
                    .iter()
                    .filter_map(|c| match c {
                        Content::Text { text } => Some(text.as_str()),
                        _ => None,
                    })
                    .collect::<Vec<_>>()
                    .join("\n"),
            ),
            _ => None,
        })
        .unwrap_or_default();
    anyhow::ensure!(!result.trim().is_empty(), "agent returned no result");
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use ioti_core::agent::testutil;
    use ioti_core::platform::{Address, Audience, Outgoing, Platform};
    use ioti_core::scopes::{self, ScopeRef};
    use ioti_core::tools::Turn;
    use ioti_router::{Catalog, ScriptedLlm};

    #[derive(Default)]
    struct Fake(Mutex<Vec<(Address, String)>>);

    impl Platform for Fake {
        fn name(&self) -> &'static str {
            "fake"
        }
        fn audience(&self, _: i64) -> Audience {
            Audience::default()
        }
        fn channel_tools(&self) -> &'static [&'static str] {
            &[]
        }
        fn online(&self, _: i64) -> bool {
            true
        }
        fn send<'a>(
            &'a self,
            _: i64,
            to: &'a Address,
            out: Outgoing,
        ) -> BoxFuture<'a, anyhow::Result<()>> {
            self.0.lock().unwrap().push((to.clone(), out.text));
            Box::pin(async { Ok(()) })
        }
        fn typing(&self, _: i64, _: &Address, _: bool) {}
    }

    fn setup(llm: Arc<ScriptedLlm>) -> (tempfile::TempDir, Arc<Core>, i64, Arc<Fake>) {
        setup_with_effort(llm, None)
    }

    fn setup_with_effort(
        llm: Arc<ScriptedLlm>,
        effort: Option<ioti_router::Effort>,
    ) -> (tempfile::TempDir, Arc<Core>, i64, Arc<Fake>) {
        setup_with_roles(llm, effort, &[("smol", "test/alternate")])
    }

    fn setup_with_roles(
        llm: Arc<ScriptedLlm>,
        effort: Option<ioti_router::Effort>,
        roles: &[(&str, &str)],
    ) -> (tempfile::TempDir, Arc<Core>, i64, Arc<Fake>) {
        let dir = tempfile::tempdir().unwrap();
        let mut alternate = testutil::model(128_000);
        alternate.id = "alternate".into();
        let catalog = Arc::new(Catalog::from_models(vec![
            testutil::model(128_000),
            alternate,
        ]));
        let core =
            Core::open_in_memory_with(dir.path().into(), llm, catalog, &[&ioti_discord::SCHEMA])
                .unwrap();
        let mut setup = testutil::turn_setup(dir.path());
        for (role, model) in roles {
            setup.roles.entry((*role).into()).or_default().model = Some((*model).into());
        }
        setup.effort = effort;
        core.set_setup(Arc::new(testutil::Fixed(setup))).unwrap();
        let owner = thread::create(&core, None).unwrap();
        let fake = Arc::new(Fake::default());
        platform::register(&core, fake.clone());
        (dir, core, owner, fake)
    }

    fn tool(core: &Arc<Core>, owner: i64, name: &'static str) -> TaskTool {
        TaskTool {
            name,
            core: core.clone(),
            owner,
            channel: Some(thread::Channel {
                platform: "fake".into(),
                address: "1/123".into(),
                label: "test".into(),
            }),
            running: Arc::default(),
        }
    }

    const NO_REPLY: &str = ioti_core::channel::NO_REPLY;
    /// The memory update pass after the owner's turn.
    const OPS: &str = r#"{"ops":[]}"#;

    async fn eventually(done: impl Fn() -> bool) {
        for _ in 0..200 {
            if done() {
                return;
            }
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        panic!("timed out");
    }

    #[tokio::test]
    async fn code_override_and_smol_fallback() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
            ScriptedLlm::text("done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
            ScriptedLlm::text("done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) =
            setup_with_roles(llm.clone(), None, &[("code", "test/alternate")]);
        register(&core).unwrap();
        let create = tool(&core, owner, "task_create");
        for (args, expected) in [
            (json!({"request":"x"}), "alternate"),
            (json!({"request":"x", "role":"code"}), "alternate"),
            (json!({"request":"x", "role":"smol"}), "m"),
        ] {
            let id = create.execute(args).unwrap()["id"].as_i64().unwrap();
            // The task's turn, then the owner's turn on its notice and its memory update pass.
            eventually(|| {
                fake.0.lock().unwrap().len() >= id as usize
                    && llm.seen.lock().unwrap().len() >= 3 * id as usize
            })
            .await;
            let task = tool(&core, owner, "task_get")
                .execute(json!({"id":id}))
                .unwrap();
            assert_eq!(task["status"], "done");
            let (_, messages) =
                thread::load_live(&core, task["thread_id"].as_i64().unwrap()).unwrap();
            assert!(
                messages
                    .iter()
                    .any(|m| matches!(m, Message::Assistant { model, .. } if model == expected))
            );
        }
        let (_dir, core, owner, _) = setup_with_roles(
            Arc::new(ScriptedLlm::new([])),
            None,
            &[("code", "test/missing")],
        );
        let error = tool(&core, owner, "task_create")
            .execute(json!({"request":"x"}))
            .unwrap_err()
            .to_string();
        assert!(error.contains("test/missing") && error.contains("code"));
    }

    #[tokio::test]
    async fn model_and_effort_selection() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
            ScriptedLlm::text("done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) =
            setup_with_effort(llm.clone(), Some(ioti_router::Effort::Low));
        register(&core).unwrap();
        let create = tool(&core, owner, "task_create");
        let def = create.def();
        assert!(def.parameters["properties"].get("model").is_none());
        assert_eq!(
            def.parameters["properties"]["role"]["enum"],
            json!(["code", "smol"])
        );
        assert!(def.parameters["properties"].get("effort").is_some());
        assert!(
            def.description.len() + serde_json::to_string(&def.parameters).unwrap().len() < 3000
        );
        for (args, expected_model, expected_effort) in [
            (json!({"request":"default"}), "m", ioti_router::Effort::Low),
            (
                json!({"request":"override", "role":"smol", "effort":"high"}),
                "alternate",
                ioti_router::Effort::High,
            ),
        ] {
            let id = create.execute(args).unwrap()["id"].as_i64().unwrap();
            eventually(|| {
                fake.0.lock().unwrap().len() >= id as usize
                    && llm.seen.lock().unwrap().len() >= 3 * id as usize
            })
            .await;
            let task = tool(&core, owner, "task_get")
                .execute(json!({"id":id}))
                .unwrap();
            assert_eq!(task["status"], "done");
            let (_, messages) =
                thread::load_live(&core, task["thread_id"].as_i64().unwrap()).unwrap();
            assert!(
                messages.iter().any(
                    |m| matches!(m, Message::Assistant { model, .. } if model == expected_model)
                )
            );
            let session = format!("thread-{}", task["thread_id"]);
            let opts = llm.seen_opts.lock().unwrap();
            let task_opts = opts
                .iter()
                .find(|o| o.session_id.as_deref() == Some(session.as_str()));
            assert_eq!(task_opts.unwrap().reasoning, Some(expected_effort));
        }
        for args in [
            json!({"request":"x", "role":"missing"}),
            json!({"request":"x", "effort":"invalid"}),
            json!({"request":"x", "role":42}),
            json!({"request":"x", "effort":null}),
        ] {
            let error = create.execute(args.clone()).unwrap_err().to_string();
            if args.get("effort").is_some() {
                assert!(error.contains("invalid effort"));
            } else {
                assert!(error.contains("invalid role"));
            }
        }
        assert_eq!(
            tool(&core, owner, "task_list")
                .execute(json!({}))
                .unwrap()
                .as_array()
                .unwrap()
                .len(),
            2
        );
    }
    #[tokio::test]
    async fn registration_and_slash_tool_add() {
        let (dir, core, owner, _) = setup(Arc::new(ScriptedLlm::new([])));
        recover(&core).unwrap();
        let turn = Turn {
            thread_id: owner,
            channel: None,
            speakers: &[],
        };
        assert!(core.tools.make("task", &core, &turn).is_none());
        let no_table: bool = core
            .db
            .with(|c| {
                Ok(c.query_row(
                    "SELECT EXISTS(SELECT 1 FROM sqlite_master WHERE name='manami_tasks')",
                    [],
                    |r| r.get(0),
                )?)
            })
            .unwrap();
        assert!(!no_table);
        register(&core).unwrap();
        for name in NAMES {
            assert!(core.tools.make(name, &core, &turn).is_none());
        }
        let group = core.tools.make("task", &core, &turn).unwrap();
        assert_eq!(group.def().name, "task");
        let actions = |core: &Arc<Core>| -> Vec<String> {
            let allowed = ioti_core::tools::lists::allowed(core, &turn).unwrap();
            let tools = core.tools.for_turn(core, &turn, &allowed);
            let Some(task) = tools.iter().find(|t| t.def().name == "task") else {
                return Vec::new();
            };
            let description = task.def().description;
            ACTIONS
                .iter()
                .filter(|(a, _)| description.contains(&format!("- {a}: ")))
                .map(|(a, _)| a.to_string())
                .collect()
        };
        assert_eq!(actions(&core), ["create", "list", "get", "message", "cancel"]);
        let scope = ScopeRef::new(scopes::THREAD, owner);
        let cx = ioti_core::slash::CommandCx::owner_in(owner);
        // The old tool names still allow their actions, and only those.
        ioti_core::tools::lists::set(&core, scope, Some(&[])).unwrap();
        assert!(actions(&core).is_empty());
        ioti_core::slash::run_in_channel(
            &core,
            &cx,
            "/tool add task_create task_list task_get task_cancel",
        )
        .await
        .unwrap()
        .unwrap();
        let list = ioti_core::tools::lists::get(&core, scope).unwrap().unwrap();
        for name in ["task_create", "task_list", "task_get", "task_cancel"] {
            assert!(list.contains(&name.to_string()));
        }
        for name in AGENT_TOOLS {
            assert!(!list.contains(&name.to_string()));
        }
        assert_eq!(actions(&core), ["create", "list", "get", "cancel"]);
        // An action name narrows the group as well.
        ioti_core::tools::lists::set(&core, scope, Some(&["message".into()])).unwrap();
        assert_eq!(actions(&core), ["message"]);
        // The group name allows every action.
        ioti_core::tools::lists::set(&core, scope, Some(&[])).unwrap();
        ioti_core::slash::run_in_channel(&core, &cx, "/tool add task")
            .await
            .unwrap()
            .unwrap();
        assert_eq!(
            ioti_core::tools::lists::get(&core, scope).unwrap().unwrap(),
            ["task"]
        );
        assert_eq!(actions(&core), ["create", "list", "get", "message", "cancel"]);
        let cx = ToolCx {
            thread_id: owner,
            cwd: dir.path().into(),
            cancel: CancellationToken::new(),
            spill_dir: None,
            model: None,
        };
        let out = group.call(json!({"action":"list"}), &cx).await;
        assert!(!out.is_error);
        assert!(matches!(&out.content[0], Content::Text { text } if text == "[]"));
    }

    #[tokio::test]
    async fn executes_in_own_thread_and_delivers_result() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::tool_call(
                "call1",
                "write",
                json!({"path":"output.txt", "content":"worked"}),
            ),
            ScriptedLlm::text("completed"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (dir, core, owner, fake) = setup(llm.clone());
        register(&core).unwrap();
        let channel = thread::Channel {
            platform: "fake".into(),
            address: "1/123".into(),
            label: "test".into(),
        };
        let turn = Turn {
            thread_id: owner,
            channel: Some(&channel),
            speakers: &[],
        };
        let create = core.tools.make("task", &core, &turn).unwrap();
        let cx = ToolCx {
            thread_id: owner,
            cwd: dir.path().into(),
            cancel: CancellationToken::new(),
            spill_dir: None,
            model: None,
        };
        let out = create.call(json!({"action":"create","args":{"request":"perform work"}}), &cx).await;
        assert!(!out.is_error);
        let Content::Text { text } = &out.content[0] else {
            panic!("expected text")
        };
        let id = serde_json::from_str::<Value>(text).unwrap()["id"]
            .as_i64()
            .unwrap();
        eventually(|| !fake.0.lock().unwrap().is_empty() && llm.seen.lock().unwrap().len() >= 4)
            .await;
        let getter = tool(&core, owner, "task_get");
        let task = getter.execute(json!({"id":id})).unwrap();
        assert_eq!(task["status"], "done");
        assert_eq!(task["result"], "completed");
        assert_ne!(task["thread_id"], owner);
        assert_eq!(
            std::fs::read_to_string(
                task_dir(&dir.path().join("work"), id).join("output.txt")
            )
            .unwrap(),
            "worked"
        );
        let sent = fake.0.lock().unwrap();
        assert_eq!(sent.len(), 1);
        assert_eq!(sent[0].0.channel, "1/123");
        assert!(sent[0].1.contains("completed"));
        let seen = llm.seen.lock().unwrap();
        let names: Vec<_> = seen[0].tools.iter().map(|t| t.name.as_str()).collect();
        assert_eq!(
            names,
            [
                "bash",
                "cargo",
                "edit",
                "gh",
                "glob",
                "grep",
                "read",
                "web_fetch",
                "web_search",
                "write"
            ]
        );
        assert_eq!(
            tool(&core, owner, "task_list")
                .execute(json!({}))
                .unwrap()
                .as_array()
                .unwrap()
                .len(),
            1
        );
        assert!(
            tool(&core, owner + 100, "task_get")
                .execute(json!({"id":id}))
                .is_err()
        );
    }

    #[tokio::test]
    async fn cancel_and_recover_running_tasks() {
        let (_dir, core, owner, fake) = setup(Arc::new(ScriptedLlm::new([])));
        register(&core).unwrap();
        let mut t = tool(&core, owner, "task_create");
        let running = t.running.clone();
        let id = t.execute(json!({"request":"cancel me"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        t.name = "task_cancel";
        assert_eq!(t.execute(json!({"id":id})).unwrap()["status"], "cancelled");
        assert!(running.lock().unwrap()[&id].cancel.is_cancelled());
        assert!(t.execute(json!({"id":id})).is_err());
        tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        assert!(fake.0.lock().unwrap().is_empty());
        core.db.with(|c| { c.execute("INSERT INTO manami_tasks (owner_thread, thread_id, request, status, created_at) VALUES (?1, 100, 'interrupted', 'running', 1)", [owner])?; Ok(()) }).unwrap();
        recover(&core).unwrap();
        let list = tool(&core, owner, "task_list").execute(json!({})).unwrap();
        assert_eq!(list[0]["status"], "failed");
        assert_eq!(list[0]["result"], "Interrupted by restart");
        assert_eq!(list[1]["status"], "cancelled");
    }

    #[tokio::test]
    async fn failure_is_sent_to_captured_main_channel() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text(""),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) = setup(llm.clone());
        register(&core).unwrap();
        platform::set_main_reply_to(
            &core,
            BOT,
            Some(platform::ReplyTo {
                platform: "fake".into(),
                channel: "1/original".into(),
            }),
        );
        let mut create = tool(&core, owner, "task_create");
        create.channel = None;
        let id = create.execute(json!({"request":"work"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        platform::set_main_reply_to(
            &core,
            BOT,
            Some(platform::ReplyTo {
                platform: "fake".into(),
                channel: "1/other".into(),
            }),
        );
        eventually(|| !fake.0.lock().unwrap().is_empty() && llm.seen.lock().unwrap().len() >= 3)
            .await;
        let task = tool(&core, owner, "task_get")
            .execute(json!({"id":id}))
            .unwrap();
        assert_eq!(task["status"], "failed");
        assert!(task["result"].as_str().unwrap().contains("no result"));
        let sent = fake.0.lock().unwrap();
        assert_eq!(sent.len(), 1);
        assert_eq!(sent[0].0.channel, "1/original");
        assert!(sent[0].1.contains("failed"));
    }

    /// The owner's conversation gets each finished task as a notice. A bare <no-reply/> sends nothing after the
    /// result; follow-up work (here: task_get) runs and still adds no text (its tool call is shown, as for any turn).
    #[tokio::test]
    async fn owner_is_notified_and_its_no_reply_sends_nothing() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("first done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
            ScriptedLlm::text("second done"),
            ScriptedLlm::tool_call("call1", "task", json!({"action":"get","args":{"id":2}})),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, _, fake) = setup(llm.clone());
        register(&core).unwrap();
        let channel = thread::Channel {
            platform: "fake".into(),
            address: "1/123".into(),
            label: "test".into(),
        };
        let owner = thread::ensure_channel(&core, &channel, &["task_get".into()]).unwrap();
        let create = tool(&core, owner, "task_create");
        let settle = async |seen: usize| {
            eventually(|| llm.seen.lock().unwrap().len() >= seen).await;
            eventually(|| ioti_core::turns::status(&core, owner).unwrap() == "idle").await;
            tokio::time::sleep(std::time::Duration::from_millis(50)).await;
        };
        let first = create.execute(json!({"request":"work"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        settle(3).await;
        {
            let sent = fake.0.lock().unwrap();
            assert_eq!(sent.len(), 1);
            assert_eq!(sent[0].0.channel, "1/123");
            assert!(sent[0].1.contains("first done"));
        }
        let second = create.execute(json!({"request":"more"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        settle(7).await;
        {
            let sent = fake.0.lock().unwrap();
            assert_eq!(sent.len(), 3);
            assert!(sent[1].1.contains("second done"));
            assert_eq!(sent[2].1, "");
        }
        let (_, messages) = thread::load_live(&core, owner).unwrap();
        let texts: Vec<_> = messages
            .iter()
            .flat_map(|m| match m {
                Message::User { content, .. } => content
                    .iter()
                    .filter_map(|c| match c {
                        Content::Text { text } => Some(text.as_str()),
                        _ => None,
                    })
                    .collect(),
                _ => Vec::new(),
            })
            .collect();
        for (id, result) in [(first, "first done"), (second, "second done")] {
            let notice = texts
                .iter()
                .find(|t| t.contains(&format!("Background task #{id} finished (done)")))
                .unwrap();
            assert!(
                notice.contains(result)
                    && notice.contains("do not summarize")
                    && notice.contains(NO_REPLY)
            );
        }
        assert!(messages.iter().any(|m| matches!(m, Message::ToolResult { tool_name, is_error: false, .. } if tool_name == "task")));
    }

    fn texts(messages: &[Message]) -> Vec<String> {
        messages.iter().map(thread::visible_text).collect()
    }

    #[tokio::test]
    async fn message_resumes_a_finished_task_with_its_history() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("first done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
            ScriptedLlm::text("second done"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) = setup(llm.clone());
        register(&core).unwrap();
        let create = tool(&core, owner, "task_create");
        let mut message = tool(&core, owner, "task_message");
        message.running = create.running.clone();
        let id = create.execute(json!({"request":"work"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        eventually(|| !fake.0.lock().unwrap().is_empty() && llm.seen.lock().unwrap().len() >= 3)
            .await;
        for args in [
            json!({"id":id}),
            json!({"id":id, "message":" "}),
            json!({"message":"x"}),
            json!({"id":id + 100, "message":"x"}),
        ] {
            assert!(message.execute(args).is_err());
        }
        assert!(
            tool(&core, owner + 100, "task_message")
                .execute(json!({"id":id, "message":"x"}))
                .is_err()
        );
        let out = message
            .execute(json!({"id":id, "message":"now the rest"}))
            .unwrap();
        assert_eq!(out, json!({"id": id, "status": "running", "resumed": true}));
        let task = tool(&core, owner, "task_get").execute(json!({"id":id})).unwrap();
        assert_eq!(task["status"], "running");
        assert!(task["finished_at"].is_null());
        eventually(|| fake.0.lock().unwrap().len() >= 2 && llm.seen.lock().unwrap().len() >= 6)
            .await;
        let task = tool(&core, owner, "task_get").execute(json!({"id":id})).unwrap();
        assert_eq!(task["status"], "done");
        assert_eq!(task["result"], "second done");
        assert!(task["finished_at"].is_i64());
        assert!(create.running.lock().unwrap().is_empty());
        assert_eq!(
            texts(&llm.seen.lock().unwrap()[3].messages),
            ["work", "first done", "now the rest"]
        );
        let sent = fake.0.lock().unwrap();
        assert_eq!(sent[1].0.channel, "1/123");
        assert!(sent[1].1.contains("second done"));
        let (_, messages) = thread::load_live(&core, owner).unwrap();
        assert!(texts(&messages).iter().any(|t| t.contains(&format!("Background task #{id} finished (done)")) && t.contains("second done")));
    }

    #[tokio::test]
    async fn message_resumes_a_cancelled_task_once_it_stopped() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("resumed"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) = setup(llm.clone());
        register(&core).unwrap();
        let mut t = tool(&core, owner, "task_create");
        let id = t.execute(json!({"request":"work"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        t.name = "task_cancel";
        t.execute(json!({"id":id})).unwrap();
        t.name = "task_message";
        let error = t
            .execute(json!({"id":id, "message":"go on"}))
            .unwrap_err()
            .to_string();
        assert!(error.contains("still stopping"));
        eventually(|| t.running.lock().unwrap().is_empty()).await;
        assert!(llm.seen.lock().unwrap().is_empty());
        assert_eq!(
            t.execute(json!({"id":id, "message":"go on"})).unwrap()["resumed"],
            true
        );
        eventually(|| !fake.0.lock().unwrap().is_empty() && llm.seen.lock().unwrap().len() >= 3)
            .await;
        t.name = "task_get";
        let task = t.execute(json!({"id":id})).unwrap();
        assert_eq!(task["status"], "done");
        assert_eq!(task["result"], "resumed");
        assert_eq!(texts(&llm.seen.lock().unwrap()[0].messages).last().unwrap(), "go on");
    }

    #[tokio::test]
    async fn message_to_a_running_task_is_read_after_its_current_work() {
        let llm = Arc::new(ScriptedLlm::new([
            ScriptedLlm::text("first"),
            ScriptedLlm::text("second"),
            ScriptedLlm::text(NO_REPLY),
            ScriptedLlm::text(OPS),
        ]));
        let (_dir, core, owner, fake) = setup(llm.clone());
        register(&core).unwrap();
        let mut t = tool(&core, owner, "task_create");
        let id = t.execute(json!({"request":"work"})).unwrap()["id"]
            .as_i64()
            .unwrap();
        t.name = "task_message";
        assert_eq!(
            t.execute(json!({"id":id, "message":"and then this"}))
                .unwrap(),
            json!({"id": id, "status": "running", "queued": true})
        );
        eventually(|| !fake.0.lock().unwrap().is_empty() && llm.seen.lock().unwrap().len() >= 4)
            .await;
        t.name = "task_get";
        let task = t.execute(json!({"id":id})).unwrap();
        assert_eq!(task["status"], "done");
        assert_eq!(task["result"], "second");
        assert_eq!(
            texts(&llm.seen.lock().unwrap()[1].messages),
            ["work", "first", "and then this"]
        );
        let (_, messages) = thread::load_live(&core, task["thread_id"].as_i64().unwrap()).unwrap();
        assert_eq!(texts(&messages), ["work", "first", "and then this", "second"]);
        let sent = fake.0.lock().unwrap();
        assert_eq!(sent.len(), 1);
        assert!(sent[0].1.contains("second"));
    }

    #[test]
    fn task_directories_live_inside_the_requesters_workspace() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = dir.path().join("work");
        let cwd = task_dir(&workspace, 10);
        assert!(cwd.starts_with(&workspace));
        let prompt = system_prompt(10, &cwd, dir.path());
        assert!(prompt.starts_with("You are a background agent."));
        assert!(prompt.contains("tasks/10/"));
        assert!(prompt.contains(&dir.path().join("skills").display().to_string()));
        assert!(prompt.contains("`/parent-work/.user_uploaded/`"));
    }

    #[test]
    fn old_task_directories_move_into_the_workspace() {
        let dir = tempfile::tempdir().unwrap();
        let old = dir.path().join("tasks");
        std::fs::create_dir_all(old.join("10/skills/aa-generation")).unwrap();
        std::fs::write(old.join("10/skills/aa-generation/SKILL.md"), "skill").unwrap();
        std::fs::create_dir_all(old.join("11")).unwrap();
        std::fs::write(old.join("11/old.txt"), "old").unwrap();
        let kept = dir.path().join("work/tasks/11");
        std::fs::create_dir_all(&kept).unwrap();
        std::fs::write(kept.join("new.txt"), "new").unwrap();
        std::fs::create_dir_all(old.join("notes")).unwrap();

        migrate_task_dirs(dir.path());

        let moved = dir.path().join("work/tasks/10/skills/aa-generation/SKILL.md");
        assert_eq!(std::fs::read_to_string(moved).unwrap(), "skill");
        assert!(!old.join("10").exists());
        // An existing destination is not overwritten, and what is not a task directory stays.
        assert_eq!(std::fs::read_to_string(kept.join("new.txt")).unwrap(), "new");
        assert!(old.join("11/old.txt").exists());
        assert!(old.join("notes").exists());
    }
}
