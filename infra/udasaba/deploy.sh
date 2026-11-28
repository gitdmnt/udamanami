#!/usr/bin/env bash
# Builds manami on udasaba and (re)starts its systemd user service. Run from a Mac with `ssh udasaba-ai` set up:
#
#   infra/udasaba/deploy.sh
#
# 1. Sends this repository and ioti-core (a sibling checkout; IOTI_CORE overrides) to ~/src on udasaba with tar
#    (udasaba has no rsync). Build output, .git and node_modules stay behind.
# 2. Builds manami (its own cargo workspace) in a rootless podman container, so udasaba needs no toolchain.
# 3. Runs deploy-local.sh there, which builds, installs ~/.local/bin/manami and the unit, and restarts the service.
#    (The same script runs on the self-hosted runner for the automatic deploy.)
set -euo pipefail

HOST=${HOST:-udasaba-ai}
REPO=$(cd "$(dirname "$0")/../.." && pwd)
IOTI_CORE=${IOTI_CORE:-$REPO/../ioti-core}
IMAGE=${IMAGE:-docker.io/library/rust:1-trixie}

[ -f "$IOTI_CORE/core/Cargo.toml" ] || { echo "ioti-core not found at $IOTI_CORE (set IOTI_CORE)" >&2; exit 1; }

send() { # <local dir> <remote dir under ~/src>
  COPYFILE_DISABLE=1 tar -C "$1" -czf - \
    --exclude=./target --exclude=./manami/target --exclude=.git --exclude=node_modules --exclude=./workers/build --exclude=./workers/target \
    --exclude=.wrangler --exclude='*.env' --exclude=.dev.vars . |
    ssh "$HOST" "mkdir -p ~/src/$2 && tar -C ~/src/$2 -xzf - --warning=no-unknown-keyword"
}

echo "sending sources"
send "$REPO" udamanami
send "$IOTI_CORE" ioti-core

echo "building on $HOST"
ssh "$HOST" "IMAGE=$IMAGE bash ~/src/udamanami/infra/udasaba/deploy-local.sh"
