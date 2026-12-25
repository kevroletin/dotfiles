import QtQuick
import Quickshell
import Quickshell.Io
import qs.Common
import qs.Services
import qs.Widgets
import qs.Modules.DBar
import qs.Modules.Plugins

// Name of the current niri workspace ("tag", see ~/.config/niri/bin/niri-tag)
// on this bar's screen; untagged workspaces show as "[N]". Click it to open
// the tag picker (niri-tag jump, as Win+G).
//
// Sizes, corners, font and colours follow DMS's own workspace switcher
// ("pills" style with labels), so the widget looks like the built-in one.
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

    // The current workspace of this bar's screen, as a one-item list.
    readonly property var tags: {
        const output = root.parentScreen?.name ?? NiriService.currentOutput;
        return (NiriService.allWorkspaces || []).filter(ws => ws.is_active && (!output || ws.output === output)).slice(0, 1);
    }

    // Same label size as the built-in switcher.
    readonly property real labelSize: Math.min(Theme.barTextSize(barThickness, barConfig?.fontScale, barConfig?.maximizeWidgetText), Math.floor(widgetThickness * BarMetrics.indicatorLabelRatio))

    // Pill thickness across the bar: the built-in "slim" pill grown to fit a label.
    readonly property real pillThickness: Math.min(widgetThickness, Math.max(widgetThickness * BarMetrics.indicatorRatio("pills", "slim", false) * BarMetrics.indicatorLabelScale, Math.max(labelSize, BarMetrics.indicatorLabelMin) / BarMetrics.indicatorLabelRatio))

    // Long names are cut with "…" so the bar keeps room for the window list.
    readonly property real labelWidthCap: labelSize * 14

    function label(ws) {
        return ws.name || ("[" + ws.idx + "]");
    }

    function openPicker() {
        Quickshell.execDetached([Quickshell.env("HOME") + "/.config/niri/bin/niri-tag", "jump"]);
    }

    component TagPill: Item {
        id: pill

        required property var ws
        // Vertical bars only have room for the first letter.
        property bool vertical: false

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
            // Plain text: no fill, only a faint hover highlight.
            color: mouse.containsMouse ? Theme.withAlpha(Theme.widgetTextColor, Theme.stateLayerHover) : "transparent"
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
            font.weight: Font.DemiBold
            color: root.dim ? Theme.withAlpha(Theme.widgetTextColor, 0.7) : Theme.widgetTextColor
        }

        MouseArea {
            id: mouse
            anchors.fill: parent
            hoverEnabled: true
            cursorShape: Qt.PointingHandCursor
            onClicked: root.openPicker()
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
