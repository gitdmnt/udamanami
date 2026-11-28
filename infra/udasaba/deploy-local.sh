#!/usr/bin/env bash
# Builds manami on this machine (udasaba) and (re)starts its systemd user service. Run as `ai` on udasaba, from the
# self-hosted runner (.github/workflows/deploy.yml) or through deploy.sh, which sends the sources from a Mac:
#
#   infra/udasaba/deploy-local.sh
#
# The repository and ioti-core must sit side by side (manami/Cargo.toml has path = "../../ioti-core/...").
# The build runs in a rootless podman container of the Rust image on Debian 13, so the binary links against udasaba's glibc.
# The cargo registry (volume manami-cargo) and target/ stay between builds.
set -euo pipefail

REPO=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
PARENT=$(dirname "$REPO")
IMAGE=${IMAGE:-docker.io/library/rust:1-trixie}

[ -f "$PARENT/ioti-core/core/Cargo.toml" ] || { echo "ioti-core not found at $PARENT/ioti-core" >&2; exit 1; }

# A runner service has no login session: point podman and systemctl --user at the user's runtime directory.
export XDG_RUNTIME_DIR=${XDG_RUNTIME_DIR:-/run/user/$(id -u)}
export DBUS_SESSION_BUS_ADDRESS=${DBUS_SESSION_BUS_ADDRESS:-unix:path=$XDG_RUNTIME_DIR/bus}
[ -S "$XDG_RUNTIME_DIR/bus" ] || { echo "no user bus at $XDG_RUNTIME_DIR/bus (is linger enabled for $(id -un)?)" >&2; exit 1; }

podman image exists localhost/manami-gh:latest || podman build -t localhost/manami-gh:latest "$REPO/infra/udasaba/gh-sandbox"

echo "building in $REPO"
podman run --rm \
  -v "$PARENT:/src" -v manami-cargo:/usr/local/cargo/registry \
  -w "/src/$(basename "$REPO")/manami" "$IMAGE" cargo build --release
install -D -m 0755 "$REPO/manami/target/release/manami" ~/.local/bin/manami
install -D -m 0644 "$REPO/infra/udasaba/manami.service" ~/.config/systemd/user/manami.service
mkdir -p ~/.local/share/udamanami && chmod 700 ~/.local/share/udamanami
[ -f ~/.local/share/udamanami/config.json ] ||
  install -m 0600 "$REPO/infra/udasaba/config.example.json" ~/.local/share/udamanami/config.json
systemctl --user daemon-reload
systemctl --user enable manami.service
systemctl --user restart manami.service
sleep 5
systemctl --user --no-pager status manami.service | head -5
journalctl --user -u manami.service -n 20 --no-pager
systemctl --user is-active --quiet manami.service || { echo "manami.service is not active" >&2; exit 1; }
