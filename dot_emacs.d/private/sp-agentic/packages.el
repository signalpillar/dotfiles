;;; packages.el --- sp-agentic layer packages file for Spacemacs. -*- lexical-binding: t -*-
;;
;; Copyright (c) 2026 Willy Rempel
;; Copyright (c) 2027 Volodymyr Vitvitskyi
;;
;; This file is not part of GNU Emacs.
;;
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Native Emacs shells for ACP agents. Adapted from the spacemacs-agentic layer:
;; https://github.com/vv111y/spacemacs-agentic/tree/13302134f5c774dd96ed9442c64375012f450810 (packages.el)

;;; Code:

(defconst sp-agentic-packages
  '(acp agent-shell)
  "Lisp packages required by the sp-agentic layer.")

(defun sp-agentic/init-acp ()
  (use-package acp
    :defer t))

(defun sp-agentic/init-agent-shell ()
  (use-package agent-shell
    :defer t
    :commands (agent-shell agent-shell-new-shell agent-shell-toggle
                           agent-shell-help-menu agent-shell-view-traffic)
    :init
    (spacemacs/declare-prefix "$A" "Agentic systems")
    (spacemacs/declare-prefix "$As" "Agent Shell")
    (spacemacs/set-leader-keys
      "$Ass" #'agent-shell
      "$Asn" #'agent-shell-new-shell
      "$Ast" #'agent-shell-toggle
      "$Ash" #'agent-shell-help-menu
      "$Asl" #'agent-shell-view-traffic)
    (setq agent-shell-dot-subdir-function #'sp-agentic/data-directory
          agent-shell-preferred-agent-config '(preselect . claude-code)
          agent-shell-agent-configs
          '(agent-shell-anthropic-make-claude-code-config
            agent-shell-openai-make-codex-config
            agent-shell-opencode-make-agent-config))
    :config
    ;; Spacemacs binds C-<tab> globally, which hides the agent-shell key.
    (evil-define-key 'motion agent-shell-mode-map
      (kbd "C-<tab>") #'agent-shell-cycle-session-mode)))

;;; packages.el ends here
