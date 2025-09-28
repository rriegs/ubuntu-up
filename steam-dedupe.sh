#!/usr/bin/env bash
# steam-dedupe.sh — minimal group perms + setgid + jdupes
# Usage: sudo ./steam-dedupe.sh [user...]
set -euo pipefail

[[ ${EUID:-$(id -u)} -eq 0 ]] || { echo "Run as root (sudo)."; exit 1; }

GROUP="steam"

# If arguments provided, use them as users. Otherwise, select all "normal" users
# (UID >= 1000 and a real login shell).
if [[ $# -gt 0 ]]; then
  USERS=("$@")
else
  mapfile -t USERS < <(getent passwd | awk -F: '($3>=1000 && $3<60000 && $7 !~ /nologin|false/){print $1}')
fi

need(){ command -v "$1" >/dev/null || { echo "Missing: $1"; exit 1; }; }
need jdupes; need getent

home(){ getent passwd "$1" | cut -d: -f6; }
canon(){ [[ -e $1 ]] && readlink -f -- "$1" || true; }

# Return Steam root for a given user, or empty on not found. Do not exit the script here;
# caller will skip users without Steam roots.
root_for(){
  local H R
  H="$(home "$1")" || { return 1; }
  R="$(canon "$H/.local/share/Steam")"
  [[ -z $R ]] && R="$(canon "$H/.steam/steam")"
  [[ -n $R ]] || return 1
  printf "%s" "$R"
}

# ensure group + membership (idempotent)
# ensure group exists
getent group "$GROUP" >/dev/null || groupadd "$GROUP"

# Resolve Steam roots for each user, adding users to the group if appropriate.
ROOTS=()
INCLUDED_USERS=()
for u in "${USERS[@]}"; do
  if r=$(root_for "$u"); then
    ROOTS+=("$r")
    INCLUDED_USERS+=("$u")
    # add to group (idempotent)
    usermod -aG "$GROUP" "$u" || true
  else
    echo "Skipping user without Steam root: $u" >&2
  fi
done

if [[ ${#ROOTS[@]} -eq 0 ]]; then
  echo "No Steam roots found for any selected users."; exit 1
fi

echo "Using roots:"
for i in "${!INCLUDED_USERS[@]}"; do
  echo "  ${INCLUDED_USERS[$i]} -> ${ROOTS[$i]}"
done

# fix group + group perms (do NOT touch 'other' bits); make dirs setgid
echo "Normalizing group ownership and permissions..."
chgrp -R "$GROUP" "${ROOTS[@]}"
chmod -R g+rwX,o-rwx "${ROOTS[@]}"
find "${ROOTS[@]}" -type d -exec chmod g+s {} +

# dry run, then confirm
echo "== jdupes dry run =="
jdupes -rm "${ROOTS[@]}" || true

read -r -p "Proceed to hardlink duplicates? [Y/n] " ans
[[ -z "${ans:-}" || "$ans" =~ ^[Yy]$ ]] || { echo "Aborted."; exit 0; }

echo "== Deduplicating with hardlinks =="
jdupes -rL "${ROOTS[@]}"

cat <<'NOTE'

Done.

Notes:
• setgid ensures new entries inherit group 'steam'; group *write* depends on the creator's umask.
  Consider launching Steam with:   umask 0002 && steam
• Hardlinks require same filesystem; cross-device pairs are skipped safely.
• Re-run this script any time before future jdupes passes to re-normalize group/perms.

NOTE
