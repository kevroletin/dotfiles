$env.config.keybindings ++= [
  {
    name: system_paste
    modifier: control
    keycode: char_y
    mode: [emacs, vi_insert, vi_normal]
    event: {
      send: executehostcommand
      cmd: "
        let clip_text = (xclip -sel clip -o)
        commandline edit --insert $clip_text
      "
    }
  }
]

$env.config.keybindings ++= [
  {
    name: user_cut_to_line_end
    modifier: control
    keycode: char_k
    mode: [emacs, vi_insert, vi_normal]
    event: {
      send: CutToLineEnd
    }
  }
]

$env.config.keybindings ++= [
  # 1. "yy" - Yank whole line to system clipboard using xclip
  {
    name: system_yank_line
    modifier: none
    keycode: char_y
    mode: [vi_normal]
    event: {
      send: sequence
      events: [
        {
          send: executehostcommand
          cmd: "
            let line = (commandline)
            $line | xclip -selection clipboard -in
          "
        }
      ]
    }
  }
]

$env.config.keybindings ++= [
  # 2. "dd" - Cut whole line to system clipboard using xclip
  {
    name: system_cut_line
    modifier: none
    keycode: char_d
    mode: [vi_normal]
    event: {
      send: sequence
      events: [
        {
          send: executehostcommand
          cmd: "
            let line = (commandline)
            $line | xclip -selection clipboard -in
            commandline edit --replace ''
          "
        }
      ]
    }
  }
]

$env.config.keybindings ++= [
  # 3. "p" - Paste system clipboard using xclip
  {
    name: system_paste_normal
    modifier: none
    keycode: char_p
    mode: [vi_normal]
    event: {
      send: executehostcommand
      cmd: "
        let clip = (xclip -selection clipboard -out)
        commandline edit --insert $clip
      "
    }
  }
]
