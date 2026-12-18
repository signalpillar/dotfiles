---
type: Architecture
title: "Emacs fonts"
description: "How chezmoi installs fonts and how GUI Emacs assigns fixed-pitch and variable-pitch fonts."
tags: [emacs, fonts, spacemacs]
status: stable
sources:
  - id: brewfile
    resource: /Brewfile
  - id: dot-spacemacs-d-init-el
    resource: /dot_spacemacs.d/init.el
  - id: markdown-reader
    resource: /dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el
  - id: markdown-reader-layer
    resource: /dot_emacs.d/private/sp-markdown-reader/packages.el
  - id: run-onchange-setup-box-sh-tmpl
    resource: /run_onchange_setup_box.sh.tmpl
---

# Emacs fonts

Chezmoi installs the fonts and deploys the Spacemacs configuration.

## Font roles

GUI Emacs uses a fixed-pitch font for code, editable tables, and source blocks.

GUI Emacs uses a variable-pitch font for Org and Markdown prose.
The default preset uses Lato for prose in GUI Org and Markdown buffers.
The regular preset uses 14-point Lato for prose.
In light GUI themes, text that inherits the default foreground uses charcoal.
Syntax faces with explicit colours keep their theme colours.

This separation keeps code aligned and improves document reading.

## Available pairs

The mapping lives in `dot_spacemacs.d/init.el` as `my/font-pairs`.

| Pair | Fixed pitch | Variable pitch | Use |
| --- | --- | --- | --- |
| `ibm-plex` | IBM Plex Mono | IBM Plex Sans | Programming and prose |
| `monaco-lato` | Monaco | Lato | Default on macOS |
| `jetbrains-lato` | JetBrainsMono Nerd Font | Lato | Default on other systems |
| `jetbrains-inter` | JetBrainsMono Nerd Font | Inter | Programming-focused pair |
| `iosevka-source-sans` | Iosevka Nerd Font | Source Sans 3 | Compact code and readable prose |
| `fira-ibm` | FiraCode Nerd Font | IBM Plex Sans | Ligatures and readable prose |

Change `my/default-font-pair` to select a pair.

For example:

```elisp
(defconst my/default-font-pair 'jetbrains-lato
  "Font pair used by GUI Emacs.")
```

Restart GUI Emacs after changing the pair.

## Font sizes

The base GUI size is 13 points with Monaco and 14 points with the other pairs.

Change `my/gui-font-size` for prose or `my/gui-mono-font-size` for fixed-pitch text.

Fontaine also provides a `large` preset for temporary magnification.

Use `M-x fontaine-set-preset` to select a preset during a session.

## GUI window padding

`spacious-padding-mode` adds 14 pixels inside the frame edge and 16 pixels on either side of window text.
One-pixel gray dividers mark both sides of a split.
Run `M-x spacious-padding-mode` to toggle the padding.

## Reproduce the setup

On macOS, `Brewfile` installs the programming and prose fonts.

On Linux, `run_onchange_setup_box.sh.tmpl` installs the matching Ubuntu packages.

Apply the chezmoi source after reviewing its diff:

```sh
chezmoi diff
chezmoi apply
```

Open an Org or Markdown buffer in a GUI frame to verify the result.

Code, editable tables, and inline code remain fixed pitch.

## Markdown reader

In a GUI Markdown buffer, press `SPC c R` to read a snapshot of the current text.
Pandoc converts the buffer to HTML.
The private `sp-markdown-reader` layer loads the local `markdown-reader` package on first use.
The reader uses Inter Variable when available and falls back to the active variable-pitch family.
It uses 14-point body text, semibold headings and smaller table cells.
SHR measures each cell with its display font before it wraps the text.
Code uses the active fixed-pitch family.
To change the family or size, run `M-x customize-group RET markdown-reader RET`.
Reopen the reader to see changes.
Press `q` to return to the source.
See [Markdown table layout](../investigations/markdown-table-reader.md) for the cause and verification steps.

## Editable Markdown tables and fenced code

Spacemacs sets `markdown-fontify-code-blocks-natively` to `t`.
A tagged fence then uses the language mode's `font-lock` faces.
Those faces inherit `default`.
`variable-pitch-mode` remaps `default` to the proportional font.
Emacs lists that face before `markdown-code-face`, so the proportional family wins.
`my/markdown-fixed-pitch-code` adds the fixed-pitch family and relative height before the syntax faces on each fence.
This keeps syntax colours and weights intact.
The same hook remaps `markdown-table-face` in GUI buffers.
`my/markdown-mono-scale` sets both sizes to 13 points with Monaco in the regular preset.
Other pairs use 80% of the prose size.
Inline code and its backticks use the same scale.

## Wrapped tables in the editor

The `sp-markdown-reader` layer installs `markdown-table-wrap` from MELPA.
GUI Markdown buffers enable its display-only companion, `markdown-table-wrap-pretty`.
The companion wraps each cell when the window width changes.
The layer gives the display overlays a fixed-pitch face so the column borders align.

* On a table, press `SPC c W` to switch between wrapped cells and Markdown source.
* Outside a table, press `SPC c W` to toggle all tables.
* To edit a specific cell, reveal the source first.
  An edit also removes the overlays for that table.
* After editing, press `SPC c W` on the table to wrap it again.

The overlays leave the saved file and copied text unchanged.
The separate `markdown-table-wrap` command rewrites rows and can change how other Markdown tools interpret the table.

## Org indent

`org-indent-mode` draws a virtual indent with `line-prefix` and `wrap-prefix` strings.
Org sizes those strings in fixed-pitch columns.
Leading spaces, list markers and hidden heading stars are buffer text.
`variable-pitch-mode` draws buffer text in the proportional font.
That font is narrower, so the two layers drift apart.

The config keeps both layers at one mono width:

| Face or function | Effect |
| --- | --- |
| `org-indent` | Inherits `fixed-pitch`. The virtual indent keeps a mono width. |
| `org-hide` | Inherits `fixed-pitch`. Hidden leading stars keep a mono width. |
| `my/org-fixed-pitch-structure` | Adds font-lock rules. Leading spaces and `-`, `+`, `1.` markers use `fixed-pitch`. |
| `org-superstar-item`, `org-superstar-ordered-item` | Inherit `fixed-pitch`. They inherit `default` otherwise and override the rule above. |

Without the last two rows, a nested list steps 8 px per level instead of 18 px.
A wrapped list row then starts up to 16 px away from its first-line text.

The font-lock rule applies in GUI frames only.
TTY frames already use one cell width.

## Theme switches

All rules above depend on `fixed-pitch` having the mono family.
Spacemacs core runs `(set-face-attribute 'fixed-pitch nil :family 'unspecified)` at startup.
The new-frame default of `fixed-pitch` then holds `ignore-defface`.
Fontaine sets the family through its own theme, so the first frame looks correct.
Each `disable-theme` calls `face-set-after-frame-default`.
That function merges the new-frame default into every frame and clears the family.
`SPC T n` disables the old theme, so one theme switch drops the mono font.

`my/fontaine-sync-new-frame-fixed-pitch` runs from `fontaine-set-preset-hook`.
It copies the preset family into the new-frame default.
The merge then writes the same family back.

`org-superstar` headline bullets `✸` and `✿` are missing from the fixed-pitch font.
Emacs draws them in a fallback font, 3 px wider.
Heading text at levels 3 and 4 then sits a few pixels off the body text.

## Org emphasis

Keep `org-fontify-emphasized-text` at `t` so Org emphasis faces attach in TTY frames.
