;;; funcs.el --- sp-agentic layer functions file for Spacemacs. -*- lexical-binding: t -*-
;;
;; Copyright (c) 2027 Volodymyr Vitvitskyi
;;
;; This file is not part of GNU Emacs.
;;
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(declare-function agent-shell-cwd "agent-shell-project")

(defun sp-agentic/data-directory (subdir)
  "Return the directory for SUBDIR of the current project's agent data.
The path hash separates projects that have the same directory name."
  (let ((project (directory-file-name (agent-shell-cwd))))
    (expand-file-name
     (file-name-concat (format "%s-%s"
                               (file-name-nondirectory project)
                               (substring (sha1 project) 0 8))
                       subdir)
     sp-agentic-data-root)))

;;; funcs.el ends here
