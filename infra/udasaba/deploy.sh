#!/usr/bin/env bash
# Builds manami on udasaba and (re)starts its systemd user service. Run from a Mac with `ssh udasaba-ai` set up:
#
#   infra/udasaba/deploy.sh
#
# 1. Sends this repository and ioti-core (a sibling checkout; IOTI_CORE overrides) to ~/src on udasaba with tar
#    (udasaba has no rsync). Build output, .git and node_modules stay behind.
# 2. Builds manami (its own cargo workspace) in a rootless podman container of the Rust image on Debian 13, so the binary links against udasaba's
#    glibc and udasaba needs no toolchain. The cargo registry and target/ stay between builds.
# 3. Installs ~/.local/bin/manami and ~/.config/systemd/user/manami.service, and restarts the service.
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
ssh "$HOST" bash -s -- "$IMAGE" <<'EOF'
set -euo pipefail
podman run --rm \
  -v "$HOME/src:/src" -v manami-cargo:/usr/local/cargo/registry \
  -w /src/udamanami/manami "$1" cargo build --release
install -D -m 0755 ~/src/udamanami/manami/target/release/manami ~/.local/bin/manami
install -D -m 0644 ~/src/udamanami/infra/udasaba/manami.service ~/.config/systemd/user/manami.service
mkdir -p ~/.local/share/udamanami && chmod 700 ~/.local/share/udamanami
[ -f ~/.local/share/udamanami/config.json ] ||
  install -m 0600 ~/src/udamanami/infra/udasaba/config.example.json ~/.local/share/udamanami/config.json
systemctl --user daemon-reload
systemctl --user enable manami.service
systemctl --user restart manami.service
sleep 5
systemctl --user --no-pager status manami.service | head -5
journalctl --user -u manami.service -n 20 --no-pager
EOF
