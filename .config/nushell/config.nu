# config.nu
#
# Installed by:
# version = "0.109.1"
#
# This file is used to override default Nushell settings, define
# (or import) custom commands, or run any other startup tasks.
# See https://www.nushell.sh/book/configuration.html
#
# Nushell sets "sensible defaults" for most configuration settings, 
# so your `config.nu` only needs to override these defaults if desired.
#
# You can open this file in your default editor using:
#     config nu
#
# You can also pretty-print and page through the documentation for configuration
# options using:
#     config nu --doc | nu-highlight | less -R
#

$env.config.history.file_format = "sqlite"
$env.config.history.isolation = true
$env.config.rm.always_trash = true
$env.config.edit_mode = "vi"
# Cut/copy/paste in the line editor use the system clipboard. Only nu builds
# that know the option get it, so older ones (like /usr/bin/nu) still start cleanly.
if "line_editor_clipboard" in ($env.config | columns) {
    $env.config.line_editor_clipboard = "system"
}
$env.config.buffer_editor = "nvim"
$env.config.cursor_shape.vi_insert = "underscore"
$env.config.cursor_shape.vi_normal = "block"

$env.PROMPT_INDICATOR = $"(ansi green)❯(ansi reset) "
$env.PROMPT_INDICATOR_VI_NORMAL = $"(ansi green)❮(ansi reset) "
$env.PROMPT_INDICATOR_VI_INSERT = $"(ansi green)❯(ansi reset) "
$env.PROMPT_MULTILINE_INDICATOR = "."

$env.config.completions.algorithm = "fuzzy"
$env.config.completions.sort = "smart"
$env.config.completions.case_sensitive = false
$env.config.show_banner = false
$env.config.completions.partial = true
$env.config.completions.use_ls_colors = true
$env.config.completions.external.enable = true
$env.config.completions.external.max_results = 50

$env.config.use_kitty_protocol = true

def --env y [...args] {
  let tmp = (mktemp -t "yazi-cwd.XXXXXX")
  # Yazi only picks ueberzugpp on sway/hyprland/wayfire. Fake WAYFIRE_SOCKET on
  # niri; ueberzugpp checks NIRI_SOCKET first, so it still uses its niri backend.
  let img_env = if ("NIRI_SOCKET" in $env) { {WAYFIRE_SOCKET: "niri"} } else { {} }
  with-env $img_env { ^yazi ...$args --cwd-file $tmp }
  let cwd = (open $tmp)
  if $cwd != $env.PWD and ($cwd | path exists) {
    cd $cwd
  }
  rm -fp $tmp
}

$env.config.keybindings ++= [
  {
    name: change_dir_with_yazi
    modifier: CONTROL
    keycode: Char_o
    mode: [emacs, vi_normal, vi_insert]
    event: {
        send: executehostcommand,
        cmd: "y"
    }
  },
  {
    name: open_editor
    modifier: CONTROL
    keycode: Char_i
    mode: [emacs, vi_normal, vi_insert]
    event: { send: openeditor }
  },
  {
    name: user_cut_to_line_end
    modifier: control
    keycode: char_k
    mode: [emacs, vi_insert, vi_normal]
    event: { edit: CutToLineEnd }
  },
  {
    # vi mode has no Ctrl+Y of its own (only emacs does); with
    # line_editor_clipboard = "system" this pastes from the system clipboard.
    name: user_paste
    modifier: control
    keycode: char_y
    mode: [emacs, vi_insert, vi_normal]
    event: { edit: PasteCutBufferBefore }
  }
]

# Separate commands by a blank line, except when we open a terminal
$env.SHELL_PROMPT_FIRST_LINE = true
$env.config.hooks = {
  pre_prompt: [{
    if $env.SHELL_PROMPT_FIRST_LINE {
      $env.SHELL_PROMPT_FIRST_LINE = false
    } else {
      print ""
    }
  }]
}

source .zoxide.nu
source .direnv.nu
source commands.nu


