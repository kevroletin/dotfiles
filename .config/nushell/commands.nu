# let tools = [hlint hoogle weeder stylish-haskell hasktags ghcid]
#
# def copy-stack-tools [] {
#     stack build --copy-compiler-tool . ...$tools
# }
#
# def stackify [] {
#   let compiler_bin = (^stack path --compiler-bin)
#   let compiler_tools_bin = (^stack path --compiler-tools-bin)
#   if (not ($compiler_tools_bin | path exists)) {
#       copy-stack-tools
#   }
#   if (not ($compiler_bin | path exists)) {
#       stack build --install-ghc
#   }
#
#   $env.PATH ++= [$compiler_bin, $compiler_tools_bin]
#   nu
# }

def --env proxyfy [] {
  $env.http_proxy = "socks5h://127.0.0.1:10808"
  $env.https_proxy = "socks5h://127.0.0.1:10808"
}

def find_test_runner [] {
  let home = $env.HOME
  loop {
    if not (pwd | str starts-with $home) {
      return null
    }
    try {
      ls "test.nu"
    } catch {
      cd ..; continue
    }
    return (pwd | path join "test.nu")
  }
}

def run-tests [] {
  let runner = find_test_runner
  if ($runner | is-empty) {
    print -e "Can't find test runner"
  } else {
    nu $runner
  }
}

def xo [] {
    wl-paste
}

def xi [] {
    to text | wl-copy $in
}

def spell_th [inp] {
  #http get $"https://en.wiktionary.org/w/index.php?title=($inp| url encode)&action=raw&section=4" | parse '{_}{{th-pron|{pron}}}{_}' | get pron | first
  http get https://en.wiktionary.org/wiki/($inp | url encode) | parse '{_}<span class="IPA">/{ipa}/</span>{_}' | get ipa | first | ~/bin/format_thai_ipa
}

alias gco = git checkout
alias gl = git log --oneline --graph
alias gst = git status
