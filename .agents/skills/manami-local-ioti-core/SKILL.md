---
name: manami-local-ioti-core
description: Build, test and clippy manami/ against a local ioti-core checkout (an ioti-core commit not pushed yet) without committing the patch or Cargo.lock.
---

# manami against a local ioti-core

Use when `manami/Cargo.toml` pins an ioti-core `rev` that is only in the local clone `/Users/naot/programs/ioti-core`
(not on GitHub yet), or when you must test manami with unpushed ioti-core changes.

## Steps

1. Bump the rev everywhere it is pinned: `manami/Cargo.toml` (`ioti-core`, `ioti-discord`, `ioti-router` in
   `[dependencies]` and `ioti-core` in `[dev-dependencies]`) and `infra/udasaba/ioti-core.rev`.
2. Cargo resolves the git rev even when it is patched, and fails with "revision ... not found" while the commit is not
   on GitHub. Put the commit into cargo's git cache from the local clone, then build `--offline`:
   ```
   git -C ~/.cargo/git/db/ioti-core-54de6bee0f669d40 fetch /Users/naot/programs/ioti-core <sha>
   ```
   (`ls ~/.cargo/git/db | grep ioti-core` if that directory name differs.)
3. Patch the three crates to the local paths. The URL key must be quoted inside the `--config` value:
   ```
   P='patch."https://github.com/gitdmnt/ioti-core"'
   cargo test --offline --manifest-path manami/Cargo.toml \
     --config "$P.ioti-core.path=\"/Users/naot/programs/ioti-core/core\"" \
     --config "$P.ioti-discord.path=\"/Users/naot/programs/ioti-core/discord\"" \
     --config "$P.ioti-router.path=\"/Users/naot/programs/ioti-core/router\""
   ```
   Same flags for `cargo clippy ... --all-targets -- -D warnings`.
4. The build rewrites `manami/Cargo.lock`. Never commit it: `git checkout manami/Cargo.lock` before committing.

## Pitfalls

- Do not run `cargo fmt` on the manami crate: main is not rustfmt-clean (no rustfmt option matches its style), so it
  rewrites most files. Format only the files you changed: `rustfmt --edition 2024 <file>`. A crate-wide
  `cargo fmt -- --check` fails on main already; report that instead of reformatting other files.
- Constructing `ioti_discord::HostCall` outside the crate needs `HostCall::new(...)` (it has a private field).
- manami tests with `ScriptedLlm`: every turn a test starts (e.g. `ioti_core::turns::enqueue` to a thread) takes one
  scripted reply per model call plus one `{"ops":[]}` for the memory update pass after the turn. A missing reply panics
  inside the turn and poisons the script's mutex, which fails later tests at random. Script those replies and wait on
  `llm.seen.lock().unwrap().len()` before the next step. A channel thread gets no tools unless
  `thread::ensure_channel`'s list names them, and a turn with tool calls sends one empty-text message (the tool-call
  display) even when it ends with `<no-reply/>`.
