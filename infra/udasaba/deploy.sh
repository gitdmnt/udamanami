#!/usr/bin/env bash
# Builds manami on udasaba and (re)starts its systemd user service. Run from a Mac with `ssh udasaba-ai` set up:
#
#   infra/udasaba/deploy.sh
#
# 1. Sends this repository to ~/src on udasaba with tar
#    (udasaba has no rsync). Build output, .git and node_modules stay behind.
# 2. Runs deploy-local.sh there (the same script the self-hosted runner runs): it builds manami in a rootless podman
#    container, installs ~/.local/bin/manami and the unit, and restarts the service.
set -euo pipefail

HOST=${HOST:-udasaba-ai}
REPO=$(cd "$(dirname "$0")/../.." && pwd)
IMAGE=${IMAGE:-docker.io/library/rust:1-trixie}

send() { # <local dir> <remote dir under ~/src>
  COPYFILE_DISABLE=1 tar -C "$1" -czf - \
    --exclude=./target --exclude=./manami/target --exclude=.git --exclude=node_modules --exclude=./workers/build --exclude=./workers/target \
    --exclude=.wrangler --exclude='*.env' --exclude=.dev.vars . |
    ssh "$HOST" "mkdir -p ~/src/$2 && tar -C ~/src/$2 -xzf - --warning=no-unknown-keyword"
}

echo "sending sources"
send "$REPO" udamanami

echo "building on $HOST"
ssh "$HOST" "IMAGE=$IMAGE bash ~/src/udamanami/infra/udasaba/deploy-local.sh"
