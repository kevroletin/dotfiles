import QtQuick
import Quickshell
import Quickshell.Io
import Quickshell.Widgets
import qs.Common
import qs.Services
import qs.Widgets
import qs.Modules.DBar
import qs.Modules.Plugins

// Bar list of the windows on this screen's current niri workspace, in the
// layout order: by column, top to bottom, floating last. Each pill shows the
// column number (the N in Win+N, see ~/.config/niri/bin/niri-win; windows in
// one column share it, floating windows have none), the app icon and the title.
// Titles share a width budget, so they get shorter as windows are added.
// Click a pill to focus the window.
//
// Other windows use the secondary-container colours the workspace pills had;
// the focused window uses the tertiary colour. A leading separator keeps it
// apart from the workspace name.
PluginComponent {
    id: root

    // Bar tone set by ~/.config/dotfiles/theme-switcher: the file holds "dim"
    // during late-night hours, anything else (or no file) means normal.
    property bool dim: false
    FileView {
        path: Quickshell.env("HOME") + "/.local/state/dms-bar/tone"
        watchChanges: true
        printErrors: false
        onLoaded: root.dim = text().trim() === "dim"
        onLoadFailed: root.dim = false
        onFileChanged: reload()
    }

    // Current workspace of this bar's screen.
    readonly property var workspace: {
        const output = root.parentScreen?.name ?? NiriService.currentOutput;
        return (NiriService.allWorkspaces || []).find(ws => ws.is_active && (!output || ws.output === output)) ?? null;
    }

    // Last focused tiled window per workspace id. Floating windows (such as
    // the quake terminal) are listed right after it, so they appear next to
    // the window you were on rather than at the end.
    property var lastTiled: ({})
    function noteFocus() {
        const f = (NiriService.windows || []).find(w => w.is_focused);
        if (f && !f.is_floating && root.lastTiled[f.workspace_id] !== f.id) {
            const m = Object.assign({}, root.lastTiled);
            m[f.workspace_id] = f.id;
            root.lastTiled = m;
        }
    }
    Connections {
        target: NiriService
        function onWindowsChanged() { root.noteFocus(); }
    }
    Component.onCompleted: noteFocus()

    readonly property var windows: {
        const ws = root.workspace;
        if (!ws)
            return [];
        const pos = w => w.layout?.pos_in_scrolling_layout ?? [0, 0];
        const all = (NiriService.windows || []).filter(w => w.workspace_id === ws.id);
        const tiled = all.filter(w => !w.is_floating)
            .sort((a, b) => (pos(a)[0] - pos(b)[0]) || (pos(a)[1] - pos(b)[1]));
        const floating = all.filter(w => w.is_floating).sort((a, b) => a.id - b.id);
        const at = tiled.findIndex(w => w.id === root.lastTiled[ws.id]);
        if (at < 0)
            return tiled.concat(floating);
        return tiled.slice(0, at + 1).concat(floating, tiled.slice(at + 1));
    }

    // Same label size and pill thickness as niriTagsBar and DMS's switcher.
    readonly property real labelSize: Math.min(Theme.barTextSize(barThickness, barConfig?.fontScale, barConfig?.maximizeWidgetText), Math.floor(widgetThickness * BarMetrics.indicatorLabelRatio))
    readonly property real pillThickness: Math.min(widgetThickness, Math.max(widgetThickness * BarMetrics.indicatorRatio("pills", "slim", false) * BarMetrics.indicatorLabelScale, Math.max(labelSize, BarMetrics.indicatorLabelMin) / BarMetrics.indicatorLabelRatio))
    readonly property real iconSize: Math.round(labelSize * 1.15)

    // Title width budget. DMS hides a bar widget that doesn't fit, so the
    // whole list stays within maxTotalWidth: each title gets at most
    // maxTitleWidth, less when there are many windows, and is cut with "…".
    // Below minTitleWidth the titles are dropped and only number and icon stay.
    readonly property real maxTitleWidth: labelSize * 20
    readonly property real minTitleWidth: labelSize * 4
    readonly property real maxTotalWidth: (parentScreen?.width ?? 1920) * 0.6
    // Width of a pill without its title: number, icon, gaps and padding.
    readonly property real pillChrome: labelSize + iconSize + Theme.spacingXS * 2 + Theme.spacingL
    readonly property real titleWidthCap: {
        const n = Math.max(1, windows.length);
        const perPill = (maxTotalWidth - separator.width - Theme.spacingXS * n) / n - pillChrome;
        return Math.min(maxTitleWidth, perPill);
    }
    readonly property bool showTitles: titleWidthCap >= minTitleWidth

    function iconFor(appId) {
        if (!appId)
            return "";
        return Paths.getAppIcon(appId, DesktopEntries.heuristicLookup(appId));
    }

    // App name from the desktop entry ("Firefox"), else the app id.
    function appName(appId) {
        if (!appId)
            return "";
        return DesktopEntries.heuristicLookup(appId)?.name || appId;
    }

    // "App: title". A trailing " - App" / " — App" in the title is dropped
    // (Firefox: "google.com — Mozilla Firefox" -> "Firefox: google.com"), and
    // a title that is just the app name shows the name alone.
    function label(w) {
        const name = appName(w.app_id);
        let title = (w.title || "").trim();
        const tail = title.match(/\s+[-—–|]\s+([^-—–|]+)$/);
        if (tail && name && tail[1].toLowerCase().includes(name.toLowerCase().split(" ").pop()))
            title = title.slice(0, tail.index).trim();
        if (!name)
            return title;
        if (!title || title.toLowerCase() === name.toLowerCase())
            return name;
        return name + ": " + title;
    }

    function focusWindow(w) {
        Quickshell.execDetached(["niri", "msg", "action", "focus-window", "--id", String(w.id)]);
    }

    // Thin bar between the workspace tags and this list.
    Rectangle {
        id: separator
        visible: false
        width: Math.max(2, Math.round(Theme.spacingXS / 2)) + Theme.spacingXS * 2
    }

    component WindowPill: Item {
        id: pill

        required property var win
        // Column number; 0 for floating windows, which have none.
        readonly property int position: win.is_floating ? 0 : (win.layout?.pos_in_scrolling_layout?.[0] ?? 0)
        property bool vertical: false
        readonly property bool current: win.is_focused

        readonly property real titleWidth: (vertical || !root.showTitles) ? 0 : Math.min(title.implicitWidth, root.titleWidthCap)
        // Dim: the focused pill is a faint tint of the accent with accent text,
        // and other text is toned down.
        readonly property color ink: root.dim ? (current ? Theme.withAlpha(Theme.tertiary, 0.9) : Theme.withAlpha(Theme.onSecondaryContainer, 0.7)) : current ? (Theme.isLightColor(Theme.tertiary, 0.5) ? Qt.rgba(0.1, 0.1, 0.1, 1) : Qt.rgba(0.97, 0.97, 0.97, 1)) : Theme.onSecondaryContainer

        implicitWidth: vertical ? root.widgetThickness : content.implicitWidth + Theme.spacingL
        implicitHeight: vertical ? Math.max(root.pillThickness, content.implicitHeight + Theme.spacingS) : root.widgetThickness

        BarPillSurface {
            anchors.centerIn: parent
            width: pill.vertical ? root.pillThickness : pill.implicitWidth
            height: pill.vertical ? pill.implicitHeight : root.pillThickness
            style: BarMetrics.widgetStyle(root.barConfig)
            vertical: pill.vertical
            pressed: mouse.pressed
            color: pill.current ? (root.dim ? Theme.withAlpha(Theme.tertiary, 0.25) : Theme.tertiary) : mouse.containsMouse ? Qt.darker(Theme.secondaryContainer, 1.08) : Theme.secondaryContainer
        }

        Grid {
            id: content
            anchors.centerIn: parent
            flow: pill.vertical ? Grid.TopToBottom : Grid.LeftToRight
            columns: pill.vertical ? 1 : 3
            rowSpacing: Theme.spacingXS / 2
            columnSpacing: Theme.spacingXS
            verticalItemAlignment: Grid.AlignVCenter
            horizontalItemAlignment: Grid.AlignHCenter

            // Column number, as in Win+<position>.
            StyledText {
                visible: pill.position > 0
                text: pill.position
                font.pixelSize: root.labelSize
                font.weight: Theme.fontWeightMedium
                color: pill.ink
                opacity: pill.position > 9 ? 0.5 : 0.8
            }

            IconImage {
                id: icon
                implicitSize: root.iconSize
                source: root.iconFor(pill.win.app_id)
                asynchronous: true
                visible: status === Image.Ready
            }

            StyledText {
                id: title
                visible: pill.titleWidth > 0
                width: pill.titleWidth
                wrapMode: Text.NoWrap
                maximumLineCount: 1
                elide: Text.ElideRight
                text: root.label(pill.win)
                font.pixelSize: root.labelSize
                font.weight: pill.current ? Theme.fontWeightMedium : Theme.fontWeight
                color: pill.ink
            }
        }

        MouseArea {
            id: mouse
            anchors.fill: parent
            hoverEnabled: true
            cursorShape: Qt.PointingHandCursor
            onClicked: root.focusWindow(pill.win)
        }
    }

    horizontalBarPill: Component {
        Row {
            spacing: Theme.spacingXS
            visible: root.windows.length > 0

            Item {
                width: separator.width
                height: root.widgetThickness
                Rectangle {
                    anchors.centerIn: parent
                    width: Math.max(2, Math.round(Theme.spacingXS / 2))
                    height: root.pillThickness
                    radius: width / 2
                    color: Theme.tertiary
                    opacity: 0.6
                }
            }

            Repeater {
                model: root.windows

                WindowPill {
                    required property var modelData
                    win: modelData
                }
            }
        }
    }

    verticalBarPill: Component {
        Column {
            spacing: Theme.spacingXS
            visible: root.windows.length > 0

            Item {
                width: root.widgetThickness
                height: separator.width
                Rectangle {
                    anchors.centerIn: parent
                    width: root.pillThickness
                    height: Math.max(2, Math.round(Theme.spacingXS / 2))
                    radius: height / 2
                    color: Theme.tertiary
                    opacity: 0.6
                }
            }

            Repeater {
                model: root.windows

                WindowPill {
                    required property var modelData
                    win: modelData
                    vertical: true
                }
            }
        }
    }
}
