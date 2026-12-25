import QtQuick
import Quickshell
import qs.Common
import qs.Services
import qs.Modules.Plugins

// Desktop widget listing the niri workspaces ("tags", see ~/.config/niri/bin/niri-tag)
// of the current output, top to bottom in the same order as niri's overview.
// Click a row to focus that workspace.
DesktopPluginComponent {
    id: root

    minWidth: 160
    minHeight: 60

    // Workspaces that stay out of the list (the quake terminal's home).
    readonly property var hiddenNames: ["scratch"]

    readonly property var rows: {
        const output = NiriService.currentOutput;
        const windows = NiriService.windows || [];
        return (NiriService.allWorkspaces || [])
            .filter(ws => (!output || ws.output === output) && !root.hiddenNames.includes(ws.name))
            .map(ws => ({
                ws: ws,
                count: windows.filter(w => w.workspace_id === ws.id).length
            }))
            // Skip unnamed empty workspaces, like the spare one niri keeps at the end.
            .filter(r => r.ws.name || r.count > 0);
    }

    Rectangle {
        anchors.fill: parent
        radius: Theme.cornerRadius
        color: Theme.hostSurface
        opacity: 0.85
    }

    Column {
        anchors.fill: parent
        anchors.margins: Theme.spacingS
        spacing: Theme.spacingXS

        Repeater {
            model: root.rows

            Rectangle {
                required property var modelData
                readonly property bool focused: modelData.ws.is_focused || modelData.ws.is_active

                width: parent.width
                height: label.implicitHeight + Theme.spacingS
                radius: Theme.cornerRadius / 2
                color: focused ? Theme.primary : "transparent"

                Text {
                    id: label
                    anchors.left: parent.left
                    anchors.right: count.left
                    anchors.leftMargin: Theme.spacingS
                    anchors.verticalCenter: parent.verticalCenter
                    elide: Text.ElideRight
                    text: modelData.ws.name || ("[" + modelData.ws.idx + "]")
                    font.pixelSize: Theme.fontSizeMedium
                    font.weight: parent.focused ? Font.Bold : Font.Normal
                    font.italic: !modelData.ws.name
                    color: parent.focused ? Theme.onPrimary : Theme.surfaceText
                }

                Text {
                    id: count
                    anchors.right: parent.right
                    anchors.rightMargin: Theme.spacingS
                    anchors.verticalCenter: parent.verticalCenter
                    text: modelData.count
                    font.pixelSize: Theme.fontSizeSmall
                    color: parent.focused ? Theme.onPrimary : Theme.surfaceVariantText
                }

                MouseArea {
                    anchors.fill: parent
                    cursorShape: Qt.PointingHandCursor
                    // niri reads numbers as indices, so use the index for
                    // unnamed or numeric names.
                    onClicked: {
                        const name = modelData.ws.name;
                        const ref = name && !/^\d+$/.test(name) ? name : String(modelData.ws.idx);
                        Quickshell.execDetached(["niri", "msg", "action", "focus-workspace", ref]);
                    }
                }
            }
        }
    }
}
