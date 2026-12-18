;;; markdown-reader.el --- Read Markdown in a GUI window -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (markdown-mode "2.5"))
;; Keywords: text, convenience

;;; Commentary:

;; Run M-x markdown-reader in a GUI Markdown buffer.  Pandoc converts
;; the current text to HTML.  SHR renders a snapshot in the same window.
;; Press q to return to the editable source.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'face-remap)
(require 'shr)
(require 'color)

(defgroup markdown-reader nil
  "Read Markdown snapshots in graphical frames."
  :group 'text)

(defcustom markdown-reader-font-family "Inter Variable"
  "Preferred prose family.  Use the variable-pitch face if unavailable."
  :type 'string)

(defcustom markdown-reader-font-size 14
  "Body size in points.  Other sizes scale with this value."
  :type '(integer :validate (lambda (widget)
                              (unless (> (widget-value widget) 0) widget))))

(defun markdown-reader--height (ratio)
  "Convert a body size RATIO to tenths of a point."
  (round (* 10 markdown-reader-font-size ratio)))

(defun markdown-reader--document ()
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

(defun markdown-reader--shade (weight)
  "Mix WEIGHT of the current foreground into the background."
  (let ((rgb (cl-mapcar (lambda (ink paper) (+ paper (* weight (- ink paper))))
                        (color-name-to-rgb (face-foreground 'default))
                        (color-name-to-rgb (face-background 'default)))))
    (apply #'color-rgb-to-hex (append rgb '(2)))))

(defun markdown-reader--tables (document)
  "Shade header cells and alternate rows with the current theme colours."
  (let ((header (markdown-reader--shade 0.12))
        (stripe (markdown-reader--shade 0.05)))
    (dolist (table (dom-by-tag document 'table))
      (dolist (cell (dom-by-tag table 'th))
        (dom-set-attribute cell 'bgcolor header))
      (cl-loop for row in (dom-by-tag table 'tr)
               for index from 0
               when (cl-evenp index)
               do (dolist (cell (dom-by-tag row 'td))
                    (dom-set-attribute cell 'bgcolor stripe))))))

(defun markdown-reader--cell (family dom)
  "Set the cell font before SHR measures DOM in a temporary buffer."
  (let* ((header (eq (dom-tag dom) 'th))
         (height (markdown-reader--height (if header 0.72 0.78)))
         (shr-current-font `(:family ,family :height ,height
                             ,@(when header '(:weight semi-bold)))))
    (shr-generic dom)))

(defun markdown-reader--token (dom)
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

(defun markdown-reader--pre (dom)
  "Keep indentation and give the entire code block a fixed-pitch face."
  (shr-ensure-paragraph)
  (let ((start (point))
        (shr-external-rendering-functions
         (cons '(span . markdown-reader--token) shr-external-rendering-functions)))
    (shr-tag-pre dom)
    (add-face-text-property
     start (point) `(:inherit fixed-pitch :extend t
                     :height ,(markdown-reader--height (/ 13.0 14))
                     :background ,(markdown-reader--shade 0.07))))
  (shr-ensure-paragraph))

(define-derived-mode markdown-reader-mode special-mode "Markdown Reader"
  "Display a read-only Markdown snapshot."
  (face-remap-add-relative 'default :height (markdown-reader--height 1))
  (face-remap-set-base 'shr-h1 :height 1.45 :weight 'semi-bold)
  (face-remap-set-base 'shr-h2 :height 1.25 :weight 'semi-bold)
  (face-remap-set-base 'shr-h3 :height 1.1 :weight 'semi-bold)
  (face-remap-add-relative 'shr-code :height (/ 13.0 14) :background (markdown-reader--shade 0.07))
  (setq-local line-spacing 0.25))

(keymap-set markdown-reader-mode-map "q" (lambda () (interactive) (quit-window t)))

;;;###autoload
(defun markdown-reader ()
  "Read the current Markdown buffer in this window.  Press q to return."
  (interactive)
  (unless (and (display-graphic-p) (derived-mode-p 'markdown-mode))
    (user-error "Open a Markdown buffer in a GUI frame"))
  (let ((family (if (find-font (font-spec :family markdown-reader-font-family))
                    markdown-reader-font-family
                  (face-attribute 'variable-pitch :family nil 'default)))
        (document (markdown-reader--document))
        (name (format "*Read %s*" (buffer-name))))
    (markdown-reader--tables document)
    (pop-to-buffer-same-window (generate-new-buffer name))
    (markdown-reader-mode)
    ;; Keep weight and slant free for headings and emphasis.
    (face-remap-set-base 'shr-text :family family)
    (let ((inhibit-read-only t)
          (shr-use-fonts t)
          (shr-use-colors t)
          (shr-inhibit-images t)
          (shr-external-rendering-functions
           `((pre . markdown-reader--pre)
             (td . ,(apply-partially #'markdown-reader--cell family))
             (th . ,(apply-partially #'markdown-reader--cell family))
             ,@shr-external-rendering-functions))
          (shr-max-width 140))
      (shr-insert-document document)
      (goto-char (point-min))
      (set-buffer-modified-p nil))))

(provide 'markdown-reader)
;;; markdown-reader.el ends here
