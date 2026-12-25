import QtQuick
import Quickshell
import qs.Common
import qs.Services
import qs.Widgets
import qs.Modules.DBar
import qs.Modules.Plugins

// Bar workspace switcher for niri tags (see ~/.config/niri/bin/niri-tag).
// One pill per workspace on this bar's screen, in niri's order. Workspaces
// without windows are left out (except the focused one), and so is
// "scratch", where the quake terminal is parked. Click a pill to switch.
//
// Sizes, corners, font and colours follow DMS's own workspace switcher
// ("pills" style with labels), so the widget looks like the built-in one.
PluginComponent {
    id: root

    // Workspaces never shown (the quake terminal's home).
    readonly property var hiddenNames: ["scratch"]

    readonly property var tags: {
        const output = root.parentScreen?.name ?? NiriService.currentOutput;
        const windows = NiriService.windows || [];
        return (NiriService.allWorkspaces || [])
            .filter(ws => (!output || ws.output === output) && !root.hiddenNames.includes(ws.name))
            .filter(ws => ws.is_active || windows.some(w => w.workspace_id === ws.id));
    }

    // Same label size as the built-in switcher.
    readonly property real labelSize: Math.min(Theme.barTextSize(barThickness, barConfig?.fontScale, barConfig?.maximizeWidgetText), Math.floor(widgetThickness * BarMetrics.indicatorLabelRatio))

    // Pill thickness across the bar: the built-in "slim" pill grown to fit a label.
    readonly property real pillThickness: Math.min(widgetThickness, Math.max(widgetThickness * BarMetrics.indicatorRatio("pills", "slim", false) * BarMetrics.indicatorLabelScale, Math.max(labelSize, BarMetrics.indicatorLabelMin) / BarMetrics.indicatorLabelRatio))

    // DMS hides a bar widget that doesn't fit next to the centre widgets, so
    // the widget keeps within a width budget: each name gets at most
    // maxLabelWidth, less when there are many tags, and is cut with "…".
    readonly property real maxLabelWidth: labelSize * 9
    readonly property real minLabelWidth: labelSize * 3
    readonly property real maxTotalWidth: (parentScreen?.width ?? 1920) * 0.33
    readonly property real labelWidthCap: {
        const n = Math.max(1, tags.length);
        const perPill = (maxTotalWidth - Theme.spacingXS * (n - 1)) / n - Theme.spacingL;
        return Math.max(minLabelWidth, Math.min(maxLabelWidth, perPill));
    }

    function label(ws) {
        return ws.name || ("[" + ws.idx + "]");
    }

    // niri reads numbers as indices, so use the index for unnamed or numeric names.
    function focusWorkspace(ws) {
        const ref = ws.name && !/^\d+$/.test(ws.name) ? ws.name : String(ws.idx);
        Quickshell.execDetached(["niri", "msg", "action", "focus-workspace", ref]);
    }

    component TagPill: Item {
        id: pill

        required property var ws
        // Vertical bars only have room for the first letter.
        property bool vertical: false
        readonly property bool current: ws.is_active

        readonly property real labelWidth: vertical ? text.implicitWidth : Math.min(text.implicitWidth, root.labelWidthCap)

        implicitWidth: vertical ? root.widgetThickness : Math.max(root.pillThickness, labelWidth + Theme.spacingL)
        implicitHeight: vertical ? Math.max(root.pillThickness, text.implicitHeight + Theme.spacingXS) : root.widgetThickness

        BarPillSurface {
            anchors.centerIn: parent
            width: pill.vertical ? root.pillThickness : pill.implicitWidth
            height: pill.vertical ? pill.implicitHeight : root.pillThickness
            style: BarMetrics.widgetStyle(root.barConfig)
            vertical: pill.vertical
            pressed: mouse.pressed
            color: pill.current ? Theme.primary : mouse.containsMouse ? Qt.darker(Theme.secondaryContainer, 1.08) : Theme.secondaryContainer
        }

        StyledText {
            id: text
            anchors.centerIn: parent
            // implicitWidth stays the full text width; width cuts it with "…".
            width: pill.labelWidth
            wrapMode: Text.NoWrap
            maximumLineCount: 1
            elide: Text.ElideRight
            horizontalAlignment: Text.AlignHCenter
            text: pill.vertical ? root.label(pill.ws).charAt(0) : root.label(pill.ws)
            font.pixelSize: root.labelSize
            font.weight: pill.current ? Theme.fontWeightMedium : Theme.fontWeight
            color: pill.current ? Theme.onPrimary : Theme.onSecondaryContainer
        }

        MouseArea {
            id: mouse
            anchors.fill: parent
            hoverEnabled: true
            cursorShape: Qt.PointingHandCursor
            onClicked: root.focusWorkspace(pill.ws)
        }
    }

    horizontalBarPill: Component {
        Row {
            spacing: Theme.spacingXS

            Repeater {
                model: root.tags

                TagPill {
                    required property var modelData
                    ws: modelData
                }
            }
        }
    }

    verticalBarPill: Component {
        Column {
            spacing: Theme.spacingXS

            Repeater {
                model: root.tags

                TagPill {
                    required property var modelData
                    ws: modelData
                    vertical: true
                }
            }
        }
    }
}
