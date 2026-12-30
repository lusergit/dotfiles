function setMax(on) {
    const w = workspace.activeWindow;
    if (w && w.maximizable) w.setMaximize(on, on);
}
registerShortcut("MaxKeysMaximize", "Maximize (no toggle)", "", () => setMax(true));
registerShortcut("MaxKeysRestore", "Restore from maximized", "", () => setMax(false));
