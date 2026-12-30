#!/usr/bin/env bash
# Run inside a Plasma 6 Wayland session, as your normal user (no sudo).
set -euo pipefail

dir="${XDG_DATA_HOME:-$HOME/.local/share}/kwin/scripts/maxkeys"
if [[ ! -f $dir/contents/code/main.js ]]; then
    echo "maxkeys not found: run 'stow plasma' first" >&2
    exit 1
fi

accel() {
    local method=$1
    shift
    gdbus call --session \
        --dest org.kde.kglobalaccel \
        --object-path /kglobalaccel \
        --method "org.kde.KGlobalAccel.$method" "$@"
}

# set_keys <component> <action> <keys>
set_keys() {
    local id="['$1', '$2', '', '']"
    accel setForeignShortcutKeys "$id" "$3" >/dev/null
    echo "$2 -> $(accel shortcutKeys "$id")"
}

# --- Caps Lock acts as Ctrl (keeps your other XKB options) ---
opts=$(kreadconfig6 --file kxkbrc --group Layout --key Options |
    tr ',' '\n' |
    sed '/^caps:/d; /^ctrl:nocaps$/d; /^ctrl:swapcaps$/d; /^$/d' |
    paste -sd, -)
kwriteconfig6 --file kxkbrc --group Layout --key Options --notify "${opts:+$opts,}ctrl:nocaps"
kwriteconfig6 --file kxkbrc --group Layout --key ResetOldOptions --type bool --notify true
dbus-send --session --type=signal /Layouts org.kde.keyboard.reloadConfig

# --- Shortcuts ---
# Qt key codes: Meta+Q = 268435537, Alt+F4 = 150994995, Meta+C = 268435523

# Meta+Q opens the activity manager by default, so free it first
set_keys plasmashell 'manage activities' '@a(ai) []'

# Close window (Alt+F4 still works)
set_keys kwin 'Window Close' '[([268435537, 0, 0, 0],), ([150994995, 0, 0, 0],)]'

# Center window
set_keys kwin 'Window Move Center' '[([268435523, 0, 0, 0],)]'

# --- KRunner in the center of the screen ---
kwriteconfig6 --file krunnerrc --group General --key FreeFloating --type bool true
kquitapp6 krunner >/dev/null 2>&1 || true   # it restarts on next use

# --- Remove the Meta+- / Meta++ / Meta+0 zoom shortcuts ---
for action in view_zoom_in view_zoom_out view_actual_size; do
    set_keys kwin "$action" '@a(ai) []'
done

# --- Meta+Up maximizes, Meta+Down restores ---
# The built-in maximize action is a toggle, so use a tiny KWin script
kwriteconfig6 --file kwinrc --group Plugins --key maxkeysEnabled --type bool true
gdbus call --session --dest org.kde.KWin --object-path /KWin \
    --method org.kde.KWin.reconfigure >/dev/null
sleep 2   # give KWin time to load the script

# Free Meta+Up / Meta+Down from quick tiling, then assign them
set_keys kwin 'Window Quick Tile Top' '@a(ai) []'
set_keys kwin 'Window Quick Tile Bottom' '@a(ai) []'
set_keys kwin 'MaxKeysMaximize' '[([285212691, 0, 0, 0],)]'
set_keys kwin 'MaxKeysRestore' '[([285212693, 0, 0, 0],)]'

# --- Meta+1..9 switch to virtual desktop 1..9 ---
for n in {1..9}; do
    # free the key from the task manager first
    set_keys plasmashell "activate task manager entry $n" '@a(ai) []'
    set_keys kwin "Switch to Desktop $n" "[([$((268435504 + n)), 0, 0, 0],)]"
done

echo "Done."
