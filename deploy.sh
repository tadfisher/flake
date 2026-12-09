#!/usr/bin/env bash
set -euo pipefail

usage() {
    echo "usage: $0 <host> [switch|boot|test|dry-activate] [ssh-target]" >&2
    exit 1
}

host=${1:-}
[ -n "$host" ] || usage
action=${2:-switch}
target=${3:-$host.local}

case $action in
    switch | boot | test | dry-activate) ;;
    *) usage ;;
esac

cd "$(dirname "$0")"
exec nixos-rebuild "$action" --flake ".#$host" --target-host "$target" --sudo --ask-elevate-password
