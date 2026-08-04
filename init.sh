#!/usr/bin/env bash
# Safe to run via:
#   bash <(curl -fsSL https://raw.githubusercontent.com/rriegs/ubuntu-up/main/init.sh)
#   bash <(wget -qO- https://raw.githubusercontent.com/rriegs/ubuntu-up/main/init.sh)
set -euo pipefail

# ── Config ────────────────────────────────────────────────────────────────────
GITHUB_REPO="rriegs/ubuntu-up"
REPO_SSH="git@github.com:$GITHUB_REPO.git"
REPO_HTTPS="https://github.com/$GITHUB_REPO.git"
CHECKOUT_DIR="$HOME/.ubuntu-up"

# ── Repo constants ────────────────────────────────────────────────────────────
# VS Code (Microsoft) — the `code` package itself drops a self-managed
# deb822 vscode.sources on first install, so no manual repo setup needed.
VSCODE_KEY_URL="https://packages.microsoft.com/keys/microsoft.asc"
VSCODE_REPO_URI="https://packages.microsoft.com/repos/code"
VSCODE_GPG="/usr/share/keyrings/microsoft.gpg"
VSCODE_LIST="/etc/apt/sources.list.d/vscode.list"

# Steam now ships natively via Ubuntu's multiverse component (steam →
# steam-installer); no Valve repo/keyring required as of 26.04.

# ── Desired packages ──────────────────────────────────────────────────────────
APT_PKGS=(aptitude code steam nautilus-dropbox emacs ibus-m17n)
SNAP_PKGS=(pied discord "obsidian --classic")

# name|check-command|install-url|shell — pipe-delimited since URLs contain colons.
CURL_INSTALLERS=(
  "Claude Code|claude|https://claude.ai/install.sh|bash"
  "Ollama|ollama|https://ollama.com/install.sh|sh"
)

# ── GNOME Shell extensions ──────────────────────────────────────────────────
# uuid:extensions.gnome.org-pk pairs, installed headlessly via the EGO API
# (no browser / GNOME Shell integration add-on needed).
GNOME_EXTENSIONS=(
  "monitor@astraext.github.io:6682"  # Astra Monitor: CPU/RAM/disk/net/GPU in the top bar
)
EXTENSIONS_NEED_RELOGIN=()  # uuids that couldn't activate live; filled in by gnome_install_all

# ── Dotfiles ──────────────────────────────────────────────────────────────────
SYMLINK_DIRS=(.emacs.d/site-lisp)

# ── UI helpers ────────────────────────────────────────────────────────────────
say()  { printf "\n\033[1;34m==>\033[0m %s\n" "$*"; }
warn() { printf "\n\033[1;33m!!\033[0m %s\n" "$*"; }
die()  { printf "\n\033[1;31mXX\033[0m %s\n" "$*"; exit 1; }

# ── Safety checks ─────────────────────────────────────────────────────────────
if [[ "${EUID:-$(id -u)}" -eq 0 ]]; then
  die "Do NOT run as root. Run as your user (this script uses sudo when needed)."
elif ! command -v sudo >/dev/null 2>&1; then
  die "sudo is required but not found. Please install/configure sudo and re-run."
fi

# ── Steps ─────────────────────────────────────────────────────────────────────
ensure_tools() {
  say "Ensuring core tools (curl, git, gpg, certs)…"
  local core_pkgs=(curl git gnupg ca-certificates)
  sudo apt-get update -o=Dpkg::Use-Pty=0
  sudo DEBIAN_FRONTEND=noninteractive apt-get install -y "${core_pkgs[@]}"
}

github_ssh_works() {
  # GitHub's SSH auth test always exits 1, success or failure — matching
  # the greeting is the only reliable signal. BatchMode disables prompts
  # (host-key confirmation, passphrases) so this fails fast, never hangs.
  # Capture output separately from the check: under pipefail, piping
  # straight into grep would let ssh's always-nonzero exit poison the
  # pipeline status even when grep matches.
  local output
  output=$(ssh -T git@github.com -o BatchMode=yes -o ConnectTimeout=5 2>&1) || true
  [[ "$output" == *"successfully authenticated"* ]]
}

clone_repo() {
  say "Cloning/updating repo → $CHECKOUT_DIR…"
  if [[ -d "$CHECKOUT_DIR/.git" ]]; then
    if [[ "$(git -C "$CHECKOUT_DIR" remote get-url origin)" != "$REPO_SSH" ]]; then
      if github_ssh_works; then
        say "Working SSH credentials found; switching remote to SSH…"
        git -C "$CHECKOUT_DIR" remote set-url origin "$REPO_SSH"
      else
        warn "No working SSH credentials found; leaving remote on HTTPS."
      fi
    fi
    git -C "$CHECKOUT_DIR" fetch --all --prune
    git -C "$CHECKOUT_DIR" pull --ff-only || true
  else
    mkdir -p "$CHECKOUT_DIR"
    local repo_url="$REPO_HTTPS"
    if github_ssh_works; then
      say "Working SSH credentials found; cloning via SSH…"
      repo_url="$REPO_SSH"
    else
      warn "No working SSH credentials found; cloning via HTTPS."
    fi
    git clone "$repo_url" "$CHECKOUT_DIR"
  fi
}

symlink_dotfiles() {
  say "Symlinking dotfiles from repo…"
  local dfdir="$CHECKOUT_DIR/dotfiles"
  if [[ ! -d "$dfdir" ]]; then
    warn "No dotfiles directory yet. Create $dfdir and re-run."
    return 0
  fi

  # Special case for directories that should be symlinked wholesale.
  for dir in "${SYMLINK_DIRS[@]}"; do
    if [[ -e "$dfdir/$dir" && ! -e "$HOME/$dir" ]]; then
      mkdir -p "$(dirname "$HOME/$dir")"
      ln -s "$dfdir/$dir" "$HOME/$dir"
    fi
  done

  while IFS= read -r -d '' file; do
    local rel="${file#$dfdir/}"
    local dest="$HOME/$rel"
    mkdir -p "$(dirname "$dest")"

    if [[ "$(readlink -f "$file")" = "$(readlink -f "$dest")" ]]; then
      continue
    elif [[ -e "$dest" && ! -L "$dest" ]]; then
      say "Backing up existing $dest → $dest.bak.$(date +%s)"
      mv "$dest" "$dest.bak.$(date +%s)"
    fi

    ln -sf "$file" "$dest"
    say "Linked: $dest → $file"
  done < <(find "$dfdir" -type f -print0)
}

setup_swapfile() {
  # Provision a predictable 16 GiB swap file (binary units) at /swap.img.
  local target_gib=16
  local swapfile="/swap.img"

  say "Configuring ${target_gib} GiB swap at ${swapfile}…"
  sudo swapoff "$swapfile" 2>/dev/null || true
  sudo rm -f "$swapfile"

  if ! sudo fallocate -l "${target_gib}GiB" "$swapfile"; then
    sudo dd if=/dev/zero of="$swapfile" bs=1M count=$((target_gib*1024)) status=progress
  fi

  sudo chmod 600 "$swapfile"
  sudo mkswap "$swapfile"
  sudo swapon "$swapfile"

  if ! grep -qE '^\s*/swap\.img\s+none\s+swap\s' /etc/fstab; then
    echo "/swap.img none swap sw 0 0" | sudo tee -a /etc/fstab >/dev/null
  fi

  sudo swapon --show
}

setup_vscode_repo() {
  # The `code` package's postinst manages its own deb822 vscode.sources file
  # once installed; do not clobber it with a legacy .list on repeat runs.
  # (A release upgrade can leave it disabled — re-enable rather than re-bootstrap.)
  local sources_file="/etc/apt/sources.list.d/vscode.sources"
  if [[ -f "$sources_file" ]]; then
    say "VS Code repo already package-managed ($sources_file); ensuring it's enabled…"
    sudo sed -i 's/^Enabled: no$/Enabled: yes/' "$sources_file"
    return 0
  fi

  say "Configuring official VS Code APT repository…"
  sudo install -m 0755 -d /usr/share/keyrings
  curl -fsSL "$VSCODE_KEY_URL" | gpg --dearmor | sudo tee "$VSCODE_GPG" >/dev/null
  sudo chmod 0644 "$VSCODE_GPG"
  echo "deb [arch=amd64,arm64,armhf signed-by=${VSCODE_GPG}] ${VSCODE_REPO_URI} stable main" \
    | sudo tee "$VSCODE_LIST" >/dev/null
}

apt_install_all() {
  # Repo setup lives here so ordering is enforced before the install.
  setup_vscode_repo
  # Steam ships natively via multiverse (steam → steam-installer) as of
  # 26.04; only the i386 arch needs enabling for the 32-bit runtime.
  sudo dpkg --add-architecture i386 || true

  say "APT refresh & installing packages…"
  sudo apt-get update -o=Dpkg::Use-Pty=0
  sudo DEBIAN_FRONTEND=noninteractive apt-get install -y "${APT_PKGS[@]}"
}

snap_install_all() {
  say "Installing Snaps and connecting useful interfaces…"
  if ! command -v snap >/dev/null 2>&1; then
    warn "snapd not found; skipping…"
    return 0
  fi

  for pkg in "${SNAP_PKGS[@]}"; do
    # Specifically allow string expansion to permit command-line arguments.
    sudo snap install $pkg || true
  done

  # Helpful Discord plugs (idempotent; harmless if already connected or unsupported)
  for pair in \
    "discord:system-observe :system-observe" \
    "discord:removable-media :removable-media" \
    "discord:camera :camera" \
    "discord:audio-record :audio-record"
  do
    sudo snap connect $pair || true
  done
}

curl_install_all() {
  local entry name check url shell
  for entry in "${CURL_INSTALLERS[@]}"; do
    IFS='|' read -r name check url shell <<< "$entry"
    if command -v "$check" >/dev/null 2>&1; then
      continue
    fi
    say "Installing $name…"
    curl -fsSL "$url" | "$shell"
  done
}

gnome_install_all() {
  if ! command -v gnome-extensions >/dev/null 2>&1; then
    warn "gnome-extensions not found (no GNOME Shell?); skipping extension installs…"
    return 0
  fi

  say "Installing GNOME Shell extensions…"
  local shell_ver
  shell_ver=$(gnome-shell --version | grep -oP '\d+' | head -1)

  for entry in "${GNOME_EXTENSIONS[@]}"; do
    local uuid="${entry%%:*}"
    local pk="${entry##*:}"

    if ! gnome-extensions list 2>/dev/null | grep -qx "$uuid"; then
      local info download_url tmp
      info=$(curl -fsSL "https://extensions.gnome.org/extension-info/?pk=${pk}&shell_version=${shell_ver}")
      download_url=$(printf '%s' "$info" | grep -oP '"download_url":\s*"\K[^"]+')
      if [[ -z "$download_url" ]]; then
        warn "No release of $uuid found for shell $shell_ver; skipping…"
        continue
      fi
      tmp=$(mktemp --suffix=.zip)
      curl -fsSL "https://extensions.gnome.org${download_url}" -o "$tmp"
      gnome-extensions install --force "$tmp"
      rm -f "$tmp"
      say "Installed: $uuid"
    fi

    # Best-effort live activation; Wayland can't hot-reload the shell to
    # pick up a brand-new extension mid-session, so track failures to flag
    # at the end rather than silently swallowing them.
    if ! gnome-extensions enable "$uuid" 2>/dev/null; then
      EXTENSIONS_NEED_RELOGIN+=("$uuid")
    fi

    # The dconf write below is the actual source of truth: GNOME Shell reads
    # enabled-extensions at its own startup scan, so this alone guarantees
    # the extension activates on the next login regardless of whether the
    # live enable above took effect.
    local current
    current=$(dconf read /org/gnome/shell/enabled-extensions 2>/dev/null)
    if [[ -z "$current" || "$current" == "@as []" ]]; then
      dconf write /org/gnome/shell/enabled-extensions "['$uuid']"
    elif [[ "$current" != *"'$uuid'"* ]]; then
      dconf write /org/gnome/shell/enabled-extensions "${current%]}, '$uuid']"
    fi
  done
}

setup_input_methods() {
  if ! command -v ibus-daemon >/dev/null 2>&1; then
    warn "ibus-daemon not found; skipping input method reload…"
    return 0
  fi

  # ibus-m17n generates its engine list at runtime by scanning
  # /usr/share/m17n/; a running ibus-daemon won't see math-latex (or any
  # m17n engine) until told to reload — no logout required, unlike
  # GNOME Shell extensions.
  say "Reloading IBus to pick up m17n engines…"
  ibus restart || true
}

load_gnome_dconf() {
  local dfile="$CHECKOUT_DIR/gnome.dconf"
  if [[ -f "$dfile" ]]; then
    say "Loading GNOME settings from gnome.dconf…"
    dconf load / < "$dfile"
  else
    warn "No gnome.dconf found. To capture your current GNOME settings for next time:"
    printf "  dconf dump / > %q\n" "$dfile"
  fi
}

post_notes() {
  cat <<'EOF'

────────────────────────────────────────────────────────
Post-run notes:
  • GNOME settings → capture & commit:
      dconf dump / > ~/.ubuntu-up/gnome.dconf
      (then: git -C ~/.ubuntu-up add gnome.dconf && git -C ~/.ubuntu-up commit -m "GNOME baseline")
  • Put dotfiles into:  ~/.ubuntu-up/dotfiles/
      (this script symlinks them to $HOME; Emacs: whole site-lisp directory symlinked)
  • Dropbox: launch once to let it fetch its proprietary daemon.
  • Steam: first run completes runtime bits; i386 arch already enabled.
  • New IBus input sources (e.g. math-latex) may need a log out/in to
      appear in the input-source switcher, same as Shell extensions.
  • Re-run this script any time after you add config to the repo.
EOF

  if [[ ${#EXTENSIONS_NEED_RELOGIN[@]} -gt 0 ]]; then
    warn "Log out/in to activate: ${EXTENSIONS_NEED_RELOGIN[*]} (Wayland can't hot-reload the shell)."
  fi
}

main() {
  ensure_tools
  clone_repo
  symlink_dotfiles
  setup_swapfile
  apt_install_all
  snap_install_all
  curl_install_all
  gnome_install_all
  setup_input_methods
  load_gnome_dconf
  post_notes
  say "All done. 🧰 Fresh Ubuntu is ready to roll."
}

main "$@"
