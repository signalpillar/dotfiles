;;; sp-agentic-test.el --- Tests for the sp-agentic layer -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the layer directory:
;;   emacs -Q --batch -l config.el -l funcs.el -l tests/sp-agentic-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)

(defun sp-agentic-test--directory (project subdir)
  "Return the data directory for SUBDIR when the shell runs in PROJECT."
  (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () project)))
    (sp-agentic/data-directory subdir)))

(ert-deftest sp-agentic-test-data-directory-is-outside-the-project ()
  (let ((sp-agentic-data-root "/state/agent-shell/"))
    (should (string-match-p
             "\\`/state/agent-shell/app-[0-9a-f]\\{8\\}/transcripts\\'"
             (sp-agentic-test--directory "/src/app/" "transcripts")))))

(ert-deftest sp-agentic-test-same-name-projects-do-not-share-data ()
  (should-not (equal (sp-agentic-test--directory "/one/app/" "transcripts")
                     (sp-agentic-test--directory "/two/app/" "transcripts"))))

(ert-deftest sp-agentic-test-trailing-slash-does-not-change-the-directory ()
  (should (equal (sp-agentic-test--directory "/one/app" "transcripts")
                 (sp-agentic-test--directory "/one/app/" "transcripts"))))

;;; sp-agentic-test.el ends here
