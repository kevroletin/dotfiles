# niri setup

niri 26.04 with DankMaterialShell (DMS). This file lists what the setup is
meant to do and where each piece lives. Requirements below were set up on
2026-12-25.

## Requirements

### Workspaces are named tags

- No numbered workspaces in `config.kdl`. Workspaces are created and found by
  name ("tag"), e.g. `feature 01`.
- Default workspaces, declared up front, top to bottom: `scratch` (hidden
  home of the quake terminal), `chat` (Slack opens there) and `main`.
- Any name works, including `#` for GitHub issues (`#123 fix login`), except
  plain numbers (niri reads them as a workspace index) and `[N]`, which is
  how untagged workspaces are shown in the pickers, the bar and the overview.

| Keys | Action |
|---|---|
| Win+G | Jump to an existing tag; rofi accepts as soon as one match is left, unknown names are ignored |
| Win+Ctrl+G | Switch to a tag, or create it when the name is new (Ctrl+Enter forces a new name that partly matches) |
| Win+Shift+G | Move the focused column to a tag (created if new) |
| Win+Alt+G | Rename the current tag; an empty name drops it |

Script: `bin/niri-tag` (`niri-tag list` prints the picker entries). which-key
also has `gw` (new/switch), `gr` (rename), `gd` (drop tag).

### Tags on the overview

- The overview (Win+O) shows a list of tags at the left edge, top to bottom in
  overview order, with the current one highlighted and window counts.
  Clicking a row switches to it. It is hidden outside the overview.
- DMS plugin: `~/.config/DankMaterialShell/plugins/niriTags/`, added as a
  desktop widget with "Show on overview only". Move it with
  `dms ipc call desktopWidget edit`.

### Current tag in the bar

- The DMS bar shows the name of the current workspace (untagged ones as
  `[N]`), cut with "…" when long. Clicking it opens the tag picker
  (`niri-tag jump`, as Win+G).
- DMS plugin: `~/.config/dms/plugins/niriTagsBar/`, placed in the bar's left
  section. DMS's own workspace switcher is still in the bar config but
  disabled (`enabled: false`), so it can be switched back on.

### Windows in the bar

- Right after the current tag, the DMS bar lists the current workspace's windows:
  column number (the N in Win+N; windows in one column share it, floating
  windows have none), app icon, and app name with title ("Firefox: google.com";
  a trailing " — App" in the title is dropped), current window highlighted.
  Other windows use the same grey-tinted pills the workspace list used to
  have; the focused window uses the theme's tertiary colour. A separator
  keeps the list apart from the workspace name. Titles share a width budget (60% of the
  screen): they get shorter as windows are added, and with many windows only
  the number and icon stay. Clicking a pill focuses the window.
- DMS plugin: `~/.config/dms/plugins/niriWindowsBar/`.

### Navigation keys

| Keys | Action |
|---|---|
| Win+1 … Win+9 | Focus column N of the current workspace, left to right. Windows stacked or tabbed in one column share its number: the first press focuses the column (the window last used there), further presses cycle through its windows top to bottom and wrap around; floating windows have no number. Past the last column, the last one is focused. Script: `bin/niri-win` |
| Win+Shift+1 … Win+Shift+9 | Move the focused column, with all its windows, to position N; the columns in between shift over. Past the last column, it goes last. Floating windows aren't moved. Script: `bin/niri-win move` |
| Win+J / Win+K | Overview closed: window below / above in the column. Overview open: workspace below / above. Script: `bin/niri-jk` |
| Win+Shift+J / Win+Shift+K | Move the window down / up within its column |
| Win+U, Win+Down / Win+I, Win+Up | Workspace below / above |
| Win+Shift+U, Win+Shift+Down / Win+Shift+I, Win+Shift+Up | Move the column to the workspace below / above |
| Win+0 | Go to the `chat` workspace; on `chat` already, back to the previous workspace. Script: `bin/niri-ws-toggle` |
| Win+Shift+0 | Move the focused column to `chat` (focus follows) |
| Win+V | Window list of the current workspace (`~/.config/dotfiles/which-key window-list`) |
| Win+Shift+V | All windows (`rofi -show window`) |

Toggling floating has no key; it is which-key `wf` (window > toggle float).

### Layouts (which-key)

One-shot arrangements of the tiled windows on the current workspace, keeping
their order. Script: `bin/niri-layout`.

- `lt` tiling: xmonad Tall, the focused window as a 50% master column on the
  left, the rest stacked in one 50% column on the right.
- `lc` columns: one column per window, equal widths filling the screen.
- `ll` normal: one column per window, each full width.

### Look and DMS integration

- All DMS-generated files in `dms/` are included in `config.kdl`.
- Gaps: 8 px between windows (DMS gaps override), matching the bar's 8 px
  side insets. The bar touches the top of the screen (bar spacing 0, length
  padding 8 in DMS settings).
- The overview backdrop colour follows the DMS dynamic (wallpaper) palette:
  matugen user template `~/.config/matugen/templates/niri-backdrop.kdl`
  (registered in `~/.config/matugen/config.toml`) writes `backdrop.kdl`,
  which `config.kdl` includes. DMS regenerates it on every theme change.
- The same template tones down the focus ring: DMS colours it with the bright
  `primary` colour, which stands out too much on dark backgrounds, so it uses
  `primary_container` (same hue, muted) instead.
- No DMS blur layer; `dms/wpblur.kdl` is not included.

### Theme switching

- `~/.config/dotfiles/theme-switcher` asks niri to reload its config after
  each switch (`niri msg action load-config-file`), so included colour files
  are picked up.
- The Solarized include (`~/.config/dotfiles/themes/niri.kdl`) is commented
  out at the end of `config.kdl`; `~` works in niri include paths.
- DMS bar tone per theme style, set by theme-switcher on every switch:

  | Style | Bar |
  |---|---|
  | `light` (9:00–17:00) | default background |
  | `early-light` (6:00–9:00), `sunset-light` ("evening", 17:00–19:00), any other `<ext>-light` | muted background (`sch`) |
  | `dark` (19:00–21:00) | slightly lighter, greyer background (`sch`) |
  | `late-dark` (21:00–6:00) | default background, dimmed text and focused-window pill |

  The background is `barConfigs[].surfaceColor` in DMS's `settings.json`;
  the dimming is read by the niriTagsBar and niriWindowsBar plugins from
  `~/.local/state/dms-bar/tone` (`dim` or `normal`). The mapping is the
  `bar_tone` function in theme-switcher.

### Quake terminal

- Win+Q toggles a floating Alacritty (`bin/niri-quake`) between the
  current workspace and `scratch`. It returns the terminal to the workspace by
  name, so it works with tags.

## Files

| Path | What |
|---|---|
| `config.kdl` | Main config |
| `dms/*.kdl` | Generated by DMS, don't edit |
| `backdrop.kdl` | Generated by matugen, don't edit |
| `bin/niri-tag`, `bin/niri-win`, `bin/niri-jk`, `bin/niri-layout`, `bin/niri-quake`, `bin/niri-ws-toggle` | Scripts used by the keys above (not on `PATH`; called by full path) |
| `config.kdl.before-tags` | Backup from before the switch to tags |

## Not done yet

- Manually assigned number tags for windows (from the original
  notes below). Win+1–9 use automatic positions only; Win+0 goes to `chat`.

