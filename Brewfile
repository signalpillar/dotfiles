# Brewfile managed by chezmoi
# This file is updated from the old nix-darwin configuration.

tap "buo/cask-upgrade"
tap "d12frosted/emacs-plus"
tap "nikitabobko/tap"

# Core Tools
brew "mplayer"
brew "cue"
brew "mas"
brew "neovim"
# Keep the complete native-compilation toolchain explicit so dependencies are
# retained and validated independently of formula transitions.
# emacs-plus@32 builds from source and needs Xcode or Command Line Tools 26.0.
# A Mac with older tools skips it. ~/.config/emacs-plus/build.yml pins the commit.
# The service runs the Emacs daemon at login, for emacsclient.
if [MacOS::Xcode.version, MacOS::CLT.version].any? { |version| version >= "26.0" }
  brew "d12frosted/emacs-plus/emacs-plus@32", start_service: true
end
brew "gcc"
brew "cmake"
brew "libgccjit"
# Emacs pdf-tools builds its epdfinfo server against poppler.
brew "poppler"
brew "pkgconf"
brew "autoconf"
brew "automake"
brew "tmux"
brew "reattach-to-user-namespace"
brew "mise"
brew "direnv"
brew "coreutils"
brew "fzf"
brew "ripgrep"
brew "fd"
brew "jq"
brew "yq"
brew "bat"
brew "eza"
brew "zoxide"
brew "bottom"
# Official tldr client. Homebrew removed the unmaintained C client formula.
brew "tlrc"
brew "cloc"
brew "entr"
brew "git"
brew "git-lfs"
brew "restic"
brew "difftastic"
brew "delta"
brew "gh"
brew "just"
brew "runme"
brew "gnupg"
brew "curl"
brew "wget"
brew "watch"
brew "ffmpeg"
brew "kew" # terminal music player, https://github.com/ravachol/kew
brew "tree"
brew "htop"
brew "mtr"
brew "iftop"
brew "wrk"
brew "pstree"
brew "pandoc"
brew "readline"
brew "graphviz"
brew "rlwrap"
brew "miller"
brew "duf"
brew "broot"
brew "mc"
brew "gdu"
brew "kubectl"
# Local dev orchestration: tilt.dev binary and the temporal CLI.
# Do not `brew services start temporal`; run `temporal server start-dev` on demand.
brew "tilt"
brew "temporal"
brew "ctop"
brew "hadolint"
brew "pngpaste"
brew "aspell"
brew "yazi"
brew "imagemagick"

# Languages (Mise handles these better, but some are good here)
brew "go"
brew "clojure"
brew "pipx"

# Casks (GUI Apps & Fonts)
cask "ghostty"
cask "clipy"
cask "hiddenbar"
cask "meetingbar"
cask "stats"
cask "1password-cli"
cask "temurin" # Java
cask "claude-code"
cask "antigravity-cli"
cask "opensuperwhisper"
cask "tinycast" # https://github.com/abue-ammar/tinycast
cask "nikitabobko/tap/aerospace" # tiling window manager, https://github.com/nikitabobko/AeroSpace
cask "simplenote" # Electron build; the App Store build updates less often
# Rancher Desktop (container engine); set the container engine to dockerd (moby), not containerd.
# Its cask conflicts with Docker Desktop, so a Mac with Docker Desktop skips it.
cask "rancher" unless File.directory?("/Applications/Docker.app")

# Fonts
cask "font-jetbrains-mono-nerd-font"
cask "font-iosevka-nerd-font"
cask "font-fira-code-nerd-font"
cask "font-comic-shanns-mono-nerd-font"
cask "font-go-mono-nerd-font"
cask "font-inconsolata-nerd-font"
cask "font-proggy-clean-tt-nerd-font"
cask "font-droid-sans-mono-nerd-font"
cask "font-ibm-plex-mono"
cask "font-ibm-plex-sans"
cask "font-inter"
cask "font-lato"
cask "font-source-sans-3"
cask "font-dejavu-sans-mono-nerd-font"
