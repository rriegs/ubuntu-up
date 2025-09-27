#!/usr/bin/env bash
# steam-dedupe.sh — minimal group perms + setgid + jdupes
# Usage: sudo ./steam-dedupe.sh <userA> <userB>
set -euo pipefail

[[ ${EUID:-$(id -u)} -eq 0 ]] || { echo "Run as root (sudo)."; exit 1; }
[[ $# -eq 2 ]] || { echo "Usage: sudo $0 <userA> <userB>"; exit 1; }

A="$1"; B="$2"; GROUP="steam"

need(){ command -v "$1" >/dev/null || { echo "Missing: $1"; exit 1; }; }
need jdupes; need getent

home(){ getent passwd "$1" | cut -d: -f6; }
canon(){ [[ -e $1 ]] && readlink -f -- "$1" || true; }

root_for(){
  local H R
  H="$(home "$1")" || { echo "No home for $1"; exit 1; }
  R="$(canon "$H/.local/share/Steam")"
  [[ -z $R ]] && R="$(canon "$H/.steam/steam")"
  [[ -n $R ]] || { echo "No Steam root for $1"; exit 1; }
  printf "%s" "$R"
}

# ensure group + membership (idempotent)
getent group "$GROUP" >/dev/null || groupadd "$GROUP"
usermod -aG "$GROUP" "$A"
usermod -aG "$GROUP" "$B"

RA="$(root_for "$A")"
RB="$(root_for "$B")"
echo "Using roots:"
echo "  $A -> $RA"
echo "  $B -> $RB"

# fix group + group perms (do NOT touch 'other' bits); make dirs setgid
echo "Normalizing group ownership and permissions..."
chgrp -R "$GROUP" "$RA" "$RB"
chmod -R g+rwX,o-rwx "$RA" "$RB"
find "$RA" "$RB" -type d -exec chmod g+s {} +

# dry run, then confirm
echo "== jdupes dry run =="
jdupes -rm "$RA" "$RB" || true

read -r -p "Proceed to hardlink duplicates? [Y/n] " ans
[[ -z "${ans:-}" || "$ans" =~ ^[Yy]$ ]] || { echo "Aborted."; exit 0; }

echo "== Deduplicating with hardlinks =="
jdupes -rL "$RA" "$RB"

cat <<'NOTE'

Done.

Notes:
• setgid ensures new entries inherit group 'steam'; group *write* depends on the creator's umask.
  Consider launching Steam with:   umask 0002 && steam
• Hardlinks require same filesystem; cross-device pairs are skipped safely.
• Re-run this script any time before future jdupes passes to re-normalize group/perms.

NOTE
