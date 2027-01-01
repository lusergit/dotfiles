#!/usr/bin/env bash
# Reload Plasma settings that were installed from the plasma stow package.
# Run after `stow plasma` when you want changes to apply without logging out.
# Global shortcuts (kglobalshortcutsrc) are read by KGlobalAccel at startup,
# so log out and back in for those changes.
set -euo pipefail

repo_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
for file in kxkbrc krunnerrc kwinrc kglobalshortcutsrc; do
    if ! cmp -s "$HOME/.config/$file" "$repo_dir/plasma/.config/$file" 2>/dev/null; then
        echo "warning: ~/.config/$file is not the stowed config (run 'stow plasma')" >&2
    fi
done

# Apply XKB options (e.g. caps lock as Ctrl)
dbus-send --session --type=signal /Layouts org.kde.keyboard.reloadConfig

# Re-read kwinrc and load/configure the maxkeys script
gdbus call --session --dest org.kde.KWin --object-path /KWin \
    --method org.kde.KWin.reconfigure >/dev/null

# Restart KRunner so krunnerrc FreeFloating takes effect
kquitapp6 krunner >/dev/null 2>&1 || true

echo "Reloaded keyboard layout, KWin, and KRunner."
echo "Log out and back in for kglobalaccel shortcut changes."
