;;; packages.el --- Markdown reader for Spacemacs -*- lexical-binding: t; -*-

(defconst sp-markdown-reader-packages
  '((markdown-reader :location local)
    markdown-table-wrap))

(defun sp-markdown-reader//enable-wrapped-tables ()
  "Wrap pipe tables in GUI Markdown buffers without changing the source."
  (when (display-graphic-p)
    (setq-local markdown-table-wrap-pretty-default-on-major-modes (list major-mode))
    (markdown-table-wrap-pretty-mode 1)))

(defun sp-markdown-reader//align-wrapped-rows (beg end &optional _width)
  "Keep wrapped rows aligned when the buffer uses proportional prose."
  (when (and (display-graphic-p) (derived-mode-p 'markdown-mode))
    ;; The companion sets each overlay to default, which inherits the prose font.
    (dolist (overlay (overlays-in beg end))
      (when (overlay-get overlay 'markdown-table-wrap-pretty-display)
        (overlay-put overlay 'face 'fixed-pitch)))))

(defun sp-markdown-reader/init-markdown-table-wrap ()
  ;; The MELPA package includes the display-only companion.
  (use-package markdown-table-wrap-pretty
    :commands (markdown-table-wrap-pretty-mode markdown-table-wrap-pretty-toggle)
    :init
    (progn
      (add-hook 'markdown-mode-hook #'sp-markdown-reader//enable-wrapped-tables)
      (dolist (mode '(markdown-mode gfm-mode))
        (spacemacs/set-leader-keys-for-major-mode
          mode "cW" #'markdown-table-wrap-pretty-toggle)))
    :config
    (advice-add 'markdown-table-wrap-pretty--decorate-table :after
                #'sp-markdown-reader//align-wrapped-rows)))

(defun sp-markdown-reader/init-markdown-reader ()
  (use-package markdown-reader
    :commands markdown-reader
    :init
    (progn
      (defalias 'my/markdown-reader #'markdown-reader)
      (dolist (mode '(markdown-mode gfm-mode))
        (spacemacs/set-leader-keys-for-major-mode mode "cR" #'markdown-reader)))))

;;; packages.el ends here
