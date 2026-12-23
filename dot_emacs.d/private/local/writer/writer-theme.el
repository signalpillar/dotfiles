;;; writer-theme.el --- Writer (light) theme, port of tonsky/sublime-scheme-writer -*- lexical-binding: t -*-

;;; Commentary:
;; Port of https://github.com/tonsky/sublime-scheme-writer Writer (light).
;; Monochromatic theme for focused long-form writing, iA Writer style.
;; Optimized for Markdown/Org.  Most code faces stay foreground-colored
;; on purpose; only comments, links, selection and diagnostics use color.

;;; Code:

(deftheme writer
  "Writer light theme, port of tonsky/sublime-scheme-writer.")

(let* ((class '((class color) (min-colors 89)))
       (fg "#1a1a1a")
       (bg "#f7f7f7")
       (accent "#58bae7")
       (highlight "#ffbc5d")
       (selection "#cee7f3")
       (inactive-selection "#dcdcdc")
       (line-highlight "#f0f0f0")
       (misspelling "#7bbf72")
       (red "#ef786c")
       (code-bg "#edeeed")
       (comment-fg "#c6c5c2")
       (muted "#706f70")
       (inserted "#3fa650")
       (deleted "#d43d2a")
       (changed "#e08a1e"))
  (custom-theme-set-faces
   'writer
   `(default ((,class (:foreground ,fg :background ,bg))))
   `(cursor ((,class (:background ,accent))))
   `(fringe ((,class (:background ,bg :foreground ,comment-fg))))
   `(linum ((,class (:background ,bg :foreground ,comment-fg))))
   `(line-number ((,class (:background ,bg :foreground ,comment-fg))))
   `(line-number-current-line ((,class (:background ,bg :foreground ,fg :weight bold))))
   `(region ((,class (:background ,selection :foreground ,fg))))
   `(secondary-selection ((,class (:background ,inactive-selection :foreground ,fg))))
   `(highlight ((,class (:background ,line-highlight))))
   `(hl-line ((,class (:background ,line-highlight))))
   `(vertical-border ((,class (:foreground ,inactive-selection))))
   `(window-divider ((,class (:foreground ,inactive-selection))))
   `(minibuffer-prompt ((,class (:foreground ,fg :weight bold))))
   `(link ((,class (:foreground ,fg :underline t))))
   `(link-visited ((,class (:foreground ,muted :underline t))))
   `(shadow ((,class (:foreground ,muted))))
   `(success ((,class (:foreground ,misspelling :weight bold))))
   `(warning ((,class (:foreground ,changed :weight bold))))
   `(error ((,class (:foreground ,red :weight bold))))

   ;; Matching parens: Sublime uses accent underline.
   `(show-paren-match ((,class (:foreground ,accent :underline t))))
   `(show-paren-mismatch ((,class (:foreground ,red :underline t :weight bold))))

   ;; Search: Sublime find_highlight is warm yellow.
   `(isearch ((,class (:background ,highlight :foreground "#000000" :weight bold))))
   `(lazy-highlight ((,class (:background ,highlight :foreground "#000000"))))
   `(match ((,class (:background ,highlight :foreground "#000000"))))
   `(isearch-fail ((,class (:background ,red :foreground "#ffffff"))))

   ;; Monochromatic font-lock: everything body text except comments/strings.
   `(font-lock-keyword-face ((,class (:foreground ,fg))))
   `(font-lock-builtin-face ((,class (:foreground ,fg))))
   `(font-lock-function-name-face ((,class (:foreground ,fg))))
   `(font-lock-variable-name-face ((,class (:foreground ,fg))))
   `(font-lock-type-face ((,class (:foreground ,fg))))
   `(font-lock-constant-face ((,class (:foreground ,fg))))
   `(font-lock-string-face ((,class (:foreground ,fg))))
   `(font-lock-doc-face ((,class (:foreground ,muted :slant italic))))
   `(font-lock-comment-face ((,class (:foreground ,comment-fg :slant italic))))
   `(font-lock-comment-delimiter-face ((,class (:foreground ,comment-fg :slant italic))))
   `(font-lock-warning-face ((,class (:foreground ,red))))
   `(font-lock-preprocessor-face ((,class (:foreground ,fg))))
   `(font-lock-negation-char-face ((,class (:foreground ,fg))))
   `(font-lock-operator-face ((,class (:foreground ,fg))))
   `(font-lock-regexp-face ((,class (:foreground ,fg))))

   ;; Spell checking: Sublime misspelling is green.
   `(flyspell-incorrect ((,class (:underline (:color ,misspelling :style wave)))))
   `(flyspell-duplicate ((,class (:underline (:color ,misspelling :style wave)))))
   `(flycheck-error ((,class (:underline (:color ,red :style wave)))))
   `(flycheck-warning ((,class (:underline (:color ,changed :style wave)))))

   ;; Mode line kept quiet and monochromatic.
   `(mode-line ((,class (:background ,inactive-selection :foreground ,fg :box nil))))
   `(mode-line-inactive ((,class (:background ,bg :foreground ,muted :box (:line-width 1 :color ,inactive-selection)))))
   `(mode-line-buffer-id ((,class (:weight bold))))
   `(header-line ((,class (:background ,bg :foreground ,muted :box nil))))

   ;; Diffs / magit.
   `(diff-added ((,class (:foreground ,inserted))))
   `(diff-removed ((,class (:foreground ,deleted))))
   `(diff-changed ((,class (:foreground ,changed))))
   `(diff-context ((,class (:foreground ,muted))))
   `(diff-file-header ((,class (:foreground ,fg :weight bold))))
   `(diff-hunk-header ((,class (:foreground ,muted))))
   `(magit-diff-added ((,class (:foreground ,inserted))))
   `(magit-diff-removed ((,class (:foreground ,deleted))))
   `(magit-diff-context ((,class (:foreground ,fg :background ,bg))))
   `(magit-diff-context-highlight ((,class (:foreground ,fg :background ,line-highlight))))
   `(magit-diff-hunk-heading ((,class (:foreground ,muted :background ,code-bg))))
   `(magit-diff-hunk-heading-highlight ((,class (:foreground ,fg :background ,selection))))
   `(magit-section-heading ((,class (:foreground ,accent :weight bold))))

   ;; Markdown / Org: headings bold body color, markup muted, code shaded.
   `(markdown-header-face ((,class (:foreground ,fg :weight bold))))
   `(markdown-header-face-1 ((,class (:foreground ,fg :weight bold :height 1.2))))
   `(markdown-header-face-2 ((,class (:foreground ,fg :weight bold :height 1.1))))
   `(markdown-header-face-3 ((,class (:foreground ,fg :weight bold))))
   `(markdown-markup-face ((,class (:foreground ,comment-fg))))
   `(markdown-url-face ((,class (:foreground ,fg :underline t))))
   `(markdown-link-face ((,class (:foreground ,fg :underline t))))
   `(markdown-link-title-face ((,class (:foreground ,comment-fg))))
   `(markdown-comment-face ((,class (:foreground ,comment-fg :slant italic))))
   `(markdown-code-face ((,class (:background ,code-bg :extend t))))
   `(markdown-pre-face ((,class (:background ,code-bg :extend t))))
   `(markdown-inline-code-face ((,class (:background ,code-bg))))
   `(markdown-blockquote-face ((,class (:foreground ,muted :slant italic))))
   `(markdown-italic-face ((,class (:slant italic))))
   `(markdown-bold-face ((,class (:weight bold))))
   `(markdown-strike-through-face ((,class (:strike-through t :foreground ,muted))))
   `(org-level-1 ((,class (:foreground ,fg :weight bold :height 1.2))))
   `(org-level-2 ((,class (:foreground ,fg :weight bold :height 1.1))))
   `(org-level-3 ((,class (:foreground ,fg :weight bold))))
   `(org-level-4 ((,class (:foreground ,fg :weight bold))))
   `(org-level-5 ((,class (:foreground ,fg))))
   `(org-level-6 ((,class (:foreground ,fg))))
   `(org-document-title ((,class (:foreground ,fg :weight bold :height 1.2))))
   `(org-link ((,class (:foreground ,fg :underline t))))
   `(org-date ((,class (:foreground ,fg :underline t))))
   `(org-footnote ((,class (:foreground ,fg :underline t))))
   `(org-code ((,class (:background ,code-bg))))
   `(org-verbatim ((,class (:background ,code-bg))))
   `(org-block ((,class (:background ,code-bg :extend t))))
   `(org-block-begin-line ((,class (:foreground ,comment-fg))))
   `(org-block-end-line ((,class (:foreground ,comment-fg))))
   `(org-meta-line ((,class (:foreground ,comment-fg))))
   `(org-quote ((,class (:foreground ,muted :slant italic))))
   `(org-verse ((,class (:foreground ,muted :slant italic))))
   `(org-comment ((,class (:foreground ,comment-fg :slant italic))))
   `(org-hide ((,class (:foreground ,bg))))
   `(org-ellipsis ((,class (:foreground ,comment-fg :underline nil))))

   ;; Completion / misc.
   `(completions-common-part ((,class (:foreground ,fg :weight bold))))
   `(company-tooltip ((,class (:background ,code-bg :foreground ,fg))))
   `(company-tooltip-selection ((,class (:background ,selection :foreground ,fg))))
   `(orderless-match-face-0 ((,class (:foreground ,fg :weight bold))))))

(provide-theme 'writer)

;;; writer-theme.el ends here
