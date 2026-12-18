---
type: Investigation
title: "Why Markdown table rows wrapped across columns in GUI Emacs"
description: "How the source face and line wrapping affect wide tables, and how to read them in Spacemacs."
sources:
  - id: init
    resource: /dot_spacemacs.d/init.el
  - id: reader
    resource: /dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el
  - id: layer
    resource: /dot_emacs.d/private/sp-markdown-reader/packages.el
---

# Why Markdown table rows wrapped across columns in GUI Emacs

## Symptom

A wide Markdown table looked like a paragraph with pipe characters.
A long cell pushed the next cell to the right.
When the row reached the window edge, the text continued at the left margin.
Readers lost the connection between a cell and its heading.

## Cause

Two independent settings affected the result.

1. **Font selection.**
   A minimal Emacs session with Markdown mode assigned `markdown-table-face` to the header.
   That face inherits `markdown-code-face`.
   Spacemacs sets the code face to fixed pitch in `dot_spacemacs.d/init.el:1351`.
   The GUI displayed table text in JetBrains Mono even when prose used Inter.
2. **Line layout.**
   The source buffer stores each row on one line.
   Emacs wraps the whole line at the window edge.
   A font change alters the wrap position but gives Emacs no column widths.
   Even aligned pipes cannot keep a long cell inside its column after a line break.

## Fix

### Wrap cells in the editor

The layer enables `markdown-table-wrap-pretty-mode` in graphical Markdown buffers.
The companion places display overlays over the original rows.
Each cell wraps within its column and the source keeps one line per row.
The overlay originally used the default face, so proportional text moved the column borders.
The layer applies fixed pitch after the companion creates the overlays.
See `dot_emacs.d/private/sp-markdown-reader/packages.el:3-33`.

Press `SPC c W` on a table to reveal its source or restore its wrapped view.
Outside a table, the same key toggles all tables.

### Read the full document

Spacemacs enables the private layer in `dot_spacemacs.d/init.el:198`.
The layer registers the reader command and key binding in `dot_emacs.d/private/sp-markdown-reader/packages.el:35-42`.
The first invocation loads the local package.
Pandoc reads the current buffer, including unsaved edits, and converts GitHub Flavored Markdown to HTML in memory.
See `dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el:38-50`.

The reader adds semibold headers and blends the theme colours for alternating rows.
See `dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el:52-78`.

The built-in Emacs HTML renderer, SHR, measures the text and wraps each cell separately.
It places the next cell at a pixel position.
The reader prefers Inter Variable and disables image loading.
If the font is unavailable, it uses the variable-pitch family from the active preset.
See `dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el:108-149`.

## Why the first reader lost emphasis

The first check confirmed the font family and column positions.
It missed the weight and slant of the displayed characters.
SHR assigned both `shr-text` and `bold` to strong text.
The first face inherited a normal weight from `variable-pitch`, so it took precedence over `bold`.
Italics still worked because the first face left the slant unspecified.

The reader now sets only the font family on `shr-text`.
The heading and emphasis faces control size, weight, and slant.
SHR also preserved spaces in code blocks but left the text in the default buffer font.
The reader now applies fixed pitch and a background to the entire block.
See `dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el:95-117`.

To check the result, compare `plain **bold** *italic*` with a fenced code block.
Use `M-x describe-char` on each sample to check the actual font.

## Why code blocks lost syntax colours

Pandoc marks tokens with HTML classes when it recognises the language of a fenced block.
SHR renders the text inside each span but ignores those classes.
The reader now maps the classes to Emacs Font Lock faces inside code blocks.
The active theme supplies the colours.
The block retains its fixed-pitch font and background.
See `dot_emacs.d/private/sp-markdown-reader/local/markdown-reader/markdown-reader.el:80-106`.

For a quick check, put `return "sample"` inside a fence with the language tag `python`.
Check the keyword and string with `M-x describe-char`.
If Pandoc cannot identify the language, the reader keeps the code in plain fixed pitch.

## Check the result

1. In GUI Spacemacs, open a Markdown file with a wide table.
2. Put the cursor on a header letter and press `C-u C-x =`.
3. Check the font and the table face in the character report.
4. Return to the source and press `SPC c R` or run `M-x markdown-reader`.
5. Check that long text continues below its own column heading.
6. Press `q` to return to the source.

The reader creates a snapshot.
After an edit or a window resize, close the reader and open it again.
Very long words can still exceed the available column width.

See [Emacs fonts](../architecture/emacs-fonts.md) for the font presets.
See [terminal table performance](markdown-table-tty-perf.md) for delays during scrolling.
