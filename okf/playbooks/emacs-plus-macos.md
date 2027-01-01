---
type: Playbook
title: "Install, run and repair Emacs on macOS"
description: "How the pinned emacs-plus build, its login service and emacsclient work, and how to repair a missing library crash."
tags: [emacs, macos, homebrew, launchd]
status: stable
sources:
  - id: brewfile
    resource: /Brewfile
    title: Homebrew packages for macOS
  - id: brew-script
    resource: /run_onchange_brew.sh.tmpl
    title: Homebrew install script
  - id: osx-script
    resource: /run_onchange_osx.sh.tmpl
    title: macOS settings and app links
  - id: build-config
    resource: /dot_config/emacs-plus/build.yml
    title: Emacs commit pin
  - id: functions
    resource: /functions.sh
    title: osx_brew_validate
---

# Short answer

`chezmoi apply` installs a pinned Emacs 32 build and starts it as a login service.
`emacsclient` connects to that service.

# Install on a new Mac

1. Install Homebrew, and Xcode or Command Line Tools 26.0 or newer.
   With older tools, the `Brewfile` skips Emacs.
2. Run `chezmoi apply` from a normal terminal.
   The formula saves the current `PATH` in the app and in the service.
3. Run `osx_brew_validate`.

Emacs compiles from source, so the first install is slow.

# Daily use

| Task | Command |
|------|---------|
| Open a GUI frame | `ecw`, or `Emacs Client.app` |
| Open a terminal frame | `emacsclient -t` |
| See the service state | `brew services info emacs-plus@32` |
| Restart the daemon | `brew services restart emacs-plus@32` |

`Emacs.app` starts a separate Emacs process, not a frame of the daemon.
Only one process can own the `server` socket.
If another Emacs owns it, the service cannot start.
Quit that Emacs, then restart the service.

# Repair a crash at launch

Symptom: macOS shows a crash window, and `emacs --version` prints `Library not loaded`.

Cause: a Homebrew upgrade replaced a library, and removed the file that Emacs links to.
Homebrew does not rebuild a formula that you compiled from a third-party tap.
On 2026-12-27, tree-sitter 0.27 replaced `libtree-sitter.0.26.dylib` in this way.

Fix:

```bash
brew reinstall emacs-plus@32
brew services restart emacs-plus@32
```

If Homebrew prints `Refusing to load formula`, run `brew trust d12frosted/emacs-plus` first.

# Update Emacs

1. Change the commit in `dot_config/emacs-plus/build.yml`.
2. Run `chezmoi apply ~/.config/emacs-plus/build.yml`.
3. Run `brew reinstall emacs-plus@32`.
4. Run `brew services restart emacs-plus@32`.

The pin fixes the Emacs commit only.
Homebrew still installs the current versions of the libraries.
