;;; markdown-reader.el --- Read Markdown in a GUI window -*- lexical-binding: t; -*-

(require 'shr)
(require 'color)

(defun my/markdown-reader-document ()
  "Convert the current buffer to an HTML tree in memory."
  (unless (executable-find "pandoc")
    (user-error "Install Pandoc to read Markdown"))
  (let ((source (current-buffer)))
    (with-temp-buffer
      (let ((output (current-buffer)))
        (with-current-buffer source
          (unless (eq 0 (call-process-region
                         (point-min) (point-max) "pandoc" nil (list output nil)
                         nil "--from=gfm" "--to=html5" "--wrap=none"))
            (user-error "Pandoc could not convert the Markdown buffer"))))
      (libxml-parse-html-region (point-min) (point-max)))))

(defun my/markdown-reader-shade (weight)
  "Mix WEIGHT of the current foreground into the background."
  (pcase-let ((`(,r ,g ,b)
               (color-blend (color-name-to-rgb (face-foreground 'default))
                            (color-name-to-rgb (face-background 'default))
                            weight)))
    (color-rgb-to-hex r g b 2)))

(defun my/markdown-reader-tables (document)
  "Shade header cells and alternate rows with the current theme colours."
  (let ((header (my/markdown-reader-shade 0.12))
        (stripe (my/markdown-reader-shade 0.05)))
    (dolist (table (dom-by-tag document 'table))
      (dolist (cell (dom-by-tag table 'th))
        (dom-set-attribute cell 'bgcolor header)
        (setf (cddr cell) (list (apply #'dom-node 'strong nil (dom-children cell)))))
      (cl-loop for row in (dom-by-tag table 'tr)
               for index from 0
               when (cl-evenp index)
               do (dolist (cell (dom-by-tag row 'td))
                    (dom-set-attribute cell 'bgcolor stripe))))))

(defun my/markdown-reader-token (dom)
  "Map Pandoc syntax classes to faces from the active Emacs theme."
  (let ((face (pcase (dom-attr dom 'class)
                ((or "kw" "cf" "im" "pp") 'font-lock-keyword-face)
                ((or "dt" "at") 'font-lock-type-face)
                ((or "fu" "ex") 'font-lock-function-name-face)
                ((or "st" "ss" "vs" "ch") 'font-lock-string-face)
                ((or "dv" "bn" "fl" "cn" "sc") 'font-lock-constant-face)
                ((or "co" "cv" "an") 'font-lock-comment-face)
                ("do" 'font-lock-doc-face)
                ("va" 'font-lock-variable-name-face)
                ((or "bu" "op" "ot" "in" "re") 'font-lock-builtin-face)
                ((or "al" "er" "wa") 'font-lock-warning-face))))
    (if face (shr-fontize-dom dom face) (shr-generic dom))))

(defun my/markdown-reader-pre (dom)
  "Keep indentation and give the entire code block a fixed-pitch face."
  (shr-ensure-paragraph)
  (let ((start (point))
        (shr-external-rendering-functions
         (cons '(span . my/markdown-reader-token) shr-external-rendering-functions)))
    (shr-tag-pre dom)
    (add-face-text-property
     start (point) `(:inherit fixed-pitch :extend t
                     :background ,(my/markdown-reader-shade 0.07))))
  (shr-ensure-paragraph))

(define-derived-mode my/markdown-reader-mode special-mode "Markdown Reader"
  "Display a read-only Markdown snapshot."
  (variable-pitch-mode 1)
  ;; SHR puts shr-text before bold and italic.  Keep weight and slant free.
  (face-remap-set-base 'shr-text :family (face-attribute 'variable-pitch :family))
  (face-remap-set-base 'shr-h1 :height 1.55 :weight 'bold)
  (face-remap-set-base 'shr-h2 :height 1.3 :weight 'bold)
  (face-remap-set-base 'shr-h3 :height 1.15 :weight 'bold :slant 'normal)
  (face-remap-add-relative 'shr-code :background (my/markdown-reader-shade 0.07))
  (setq-local line-spacing 0.2))

(keymap-set my/markdown-reader-mode-map "q" (lambda () (interactive) (quit-window t)))

(defun my/markdown-reader ()
  "Read the current Markdown buffer in this window.  Press q to return."
  (interactive)
  (unless (and (display-graphic-p) (derived-mode-p 'markdown-mode))
    (user-error "Open a Markdown buffer in a GUI frame"))
  (let ((document (my/markdown-reader-document))
        (name (format "*Read %s*" (buffer-name))))
    (my/markdown-reader-tables document)
    (pop-to-buffer-same-window (generate-new-buffer name))
    (my/markdown-reader-mode)
    (let ((inhibit-read-only t)
          (shr-use-fonts t)
          (shr-use-colors t)
          (shr-inhibit-images t)
          (shr-external-rendering-functions
           (cons '(pre . my/markdown-reader-pre) shr-external-rendering-functions))
          (shr-max-width 140))
      (shr-insert-document document)
      (goto-char (point-min))
      (set-buffer-modified-p nil))))

(dolist (mode '(markdown-mode gfm-mode))
  (spacemacs/set-leader-keys-for-major-mode mode "cR" #'my/markdown-reader))
