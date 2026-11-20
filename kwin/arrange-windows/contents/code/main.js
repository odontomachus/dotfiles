const builtInPanel = /^(eDP|LVDS|DSI)/;

const layout = [
    { app: /firefox/i, onExternal: true, tile: () => workspace.slotWindowQuickTileTopLeft() },
    { app: /alacritty/i, onExternal: true, tile: () => workspace.slotWindowQuickTileBottom() },
    { app: /emacs/i, onExternal: true, tile: () => workspace.slotWindowQuickTileRight() },
    { app: /slack/i, onExternal: false },
];

function arrangeWindows() {
    const externalScreen = workspace.screens.find(screen => !builtInPanel.test(screen.name));
    const internalScreen = workspace.screens.find(screen => builtInPanel.test(screen.name));
    const previouslyActiveWindow = workspace.activeWindow;

    for (const window of workspace.windowList()) {
        const rule = window.normalWindow && layout.find(rule => rule.app.test(window.resourceClass));
        const screen = rule && (rule.onExternal ? externalScreen : internalScreen);
        if (!screen) {
            continue;
        }
        workspace.sendClientToScreen(window, screen);
        // Maximizing clears any existing quick tile, which would otherwise make the
        // quick tile action toggle the window back out of its tile.
        window.setMaximize(true, true);
        if (rule.tile) {
            workspace.activeWindow = window;
            rule.tile();
        }
    }

    workspace.activeWindow = previouslyActiveWindow;
}

registerShortcut("ArrangeWindows", "Arrange Firefox, Alacritty, Emacs and Slack", "Super+1", arrangeWindows);
