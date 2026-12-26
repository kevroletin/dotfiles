# DankMaterialShell (DMS)

## Don't track `~/.local/state/dms/session.json` in git

DMS keeps its runtime state in `~/.local/state/dms/session.json`, outside
this folder. Keep it out of the dotfiles repo:

- It is machine state, not configuration. DMS rewrites it constantly
  (current wallpaper, light/dark mode, desktop widget positions, last media
  player), so tracking it only produces noise and merge conflicts.
- It holds private data: weather coordinates, launcher search history and
  home folder paths.
- DMS recreates it on a new machine, so there is nothing worth restoring.

The one setting from it that matters here, the position of the "Niri Tags"
overview widget, is quick to set again by dragging:

    dms ipc call desktopWidget edit

`settings.json` in this folder (bar layout, widgets, gaps) is kept out of git
too: DMS writes it with absolute home folder paths. Only this README and
`plugins/niriTags/`, `plugins/niriTagsBar/` are tracked.

## Settings on another machine

`settings.json` and `plugin_settings.json` stay out of git (home paths, the
paired phone's ID, constant rewrites). Tracked, portable copies sit next to
them, with the home folder written as `@HOME@`:

- `./sync-settings save` copies the live settings into
  `settings.template.json` and `plugin_settings.template.json`. Run it after
  changing DMS settings, then commit.
- `./sync-settings apply` writes the templates over the live settings (the old
  files go to the trash). Run it once on a new machine or account, then restart
  DMS (`systemctl --user restart dms`).

