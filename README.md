# ubuntu-up

Scripts and configurations to booststrap Ubuntu installations.

## Invoke

```bash
# run from the internet:
bash <(curl -fsSL https://raw.githubusercontent.com/rriegs/ubuntu-up/main/init.sh)
bash <(wget -qO- https://raw.githubusercontent.com/rriegs/ubuntu-up/main/init.sh)

# or, run from the cloned repo:
# git clone https://github.com/rriegs/ubuntu-up.git ~/.ubuntu-up
# ~/.ubuntu-up/init.sh
```

## What it does

In order:

- Symlinks files from `~/.ubuntu-up/dotfiles/` into `$HOME`.
- Provisions a 16 GiB swapfile at `/swap.img`.
- Adds the VS Code APT repo/key (idempotent — re-enables it if a release upgrade disabled it, rather than re-bootstrapping over the package-managed sources file) and enables the i386 architecture for Steam (ships natively via Ubuntu's `multiverse` component as of 26.04, no third-party repo needed), then installs the configured APT packages.
- Installs Snap packages and connects a few useful Discord interfaces.
- Installs Claude Code and Ollama via their official installer scripts.
- Installs and enables configured GNOME Shell extensions headlessly via the extensions.gnome.org API (no browser add-on needed).
- Reloads IBus so newly installed input method engines (e.g. LaTeX math input via `ibus-m17n`) become selectable.
- Loads `~/.ubuntu-up/gnome.dconf` into dconf if present.

## Notes

- Do not run as root; the script uses `sudo` when needed and will exit if EUID=0.
- Snap steps are skipped if `snap`/`snapd` isn't available.
- Dropbox and Steam may need a first interactive run to finish setup.
- GNOME Shell extensions and new IBus input sources may need a log out/in to actually activate — Wayland can't hot-reload the shell mid-session. The script will tell you at the end if anything needs this.

## Maintaining

- Edit `APT_PKGS`, `SNAP_PKGS`, `CURL_INSTALLERS`, `GNOME_EXTENSIONS`, or `SYMLINK_DIRS` in `init.sh` to change behavior.
- To capture GNOME settings:

```bash
dconf dump / > ~/.ubuntu-up/gnome.dconf
git -C ~/.ubuntu-up add gnome.dconf && git -C ~/.ubuntu-up commit -m "GNOME baseline"
```

That's it. Keep the repo in `~/.ubuntu-up` and re-run the script after changes.
