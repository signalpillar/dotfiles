;; -*- mode: emacs-lisp; lexical-binding: t -*-
;; This file is loaded by Spacemacs at startup.
;; It must be stored in your home directory.

(defun capture-weekly-file ()
  "Generate a file name based on the current week."
  (expand-file-name (format-time-string "%Y-%W.org") "~/Documents/work-journal/"))

(defconst my/font-pairs
  '((ibm-plex :fixed "IBM Plex Mono" :variable "IBM Plex Sans")
    (monaco-lato :fixed "Monaco" :variable "Lato")
    (jetbrains-lato :fixed "JetBrainsMono Nerd Font" :variable "Lato")
    (jetbrains-inter :fixed "JetBrainsMono Nerd Font" :variable "Inter")
    (iosevka-source-sans :fixed "Iosevka Nerd Font" :variable "Source Sans 3")
    (fira-ibm :fixed "FiraCode Nerd Font" :variable "IBM Plex Sans"))
  "Font pairs for programming and prose.")

(defconst my/default-font-pair
  (if (eq system-type 'darwin) 'monaco-lato 'jetbrains-lato)
  "Font pair used by GUI Emacs.")

(defconst my/gui-font-size 14
  "GUI prose font size in points.")

(defconst my/gui-mono-font-size
  (if (eq my/default-font-pair 'monaco-lato) 13 my/gui-font-size)
  "Base fixed-pitch GUI font size in points.")

(defun my/font-family (role)
  "Return ROLE from `my/default-font-pair'."
  (or (plist-get (cdr (assq my/default-font-pair my/font-pairs)) role)
      (user-error "Unknown font pair: %s" my/default-font-pair)))

(defconst my/paper-background "#F3EFE8"
  "Warm paper tone used as the background of light themes.")

(defun dotspacemacs/layers ()
  "Layer configuration:
This function should only modify configuration layer settings."
  (setq-default
   ;; Base distribution to use. This is a layer contained in the directory
   ;; `+distribution'. For now available distributions are `spacemacs-base'
   ;; or `spacemacs'. (default 'spacemacs)
   dotspacemacs-distribution 'spacemacs

   spacemacs-keep-legacy-current-buffer-delete-bindings nil

   ;; Lazy installation of layers (i.e. layers are installed only when a file
   ;; with a supported type is opened). Possible values are `all', `unused'
   ;; and `nil'. `unused' will lazy install only unused layers (i.e. layers
   ;; not listed in variable `dotspacemacs-configuration-layers'), `all' will
   ;; lazy install any layer that support lazy installation even the layers
   ;; listed in `dotspacemacs-configuration-layers'. `nil' disable the lazy
   ;; installation feature and you have to explicitly list a layer in the
   ;; variable `dotspacemacs-configuration-layers' to install it.
   ;; (default 'unused)
   dotspacemacs-enable-lazy-installation 'nil

   ;; If non-nil then Spacemacs will ask for confirmation before installing
   ;; a layer lazily. (default t)
   dotspacemacs-ask-for-lazy-installation nil

   ;; List of additional paths where to look for configuration layers.
   ;; Paths must have a trailing slash (i.e. "~/.mycontribs/")
   dotspacemacs-configuration-layer-path '()

   ;; List of configuration layers to load.
   dotspacemacs-configuration-layers
   '(yaml
     clojure
     whisper
     (treemacs :variables
               treemacs-use-follow-mode t
               treemacs-use-scope-type 'Perspectives
               treemacs-use-git-mode 'simple
               reemacs-use-all-the-icons-theme t
               treemacs-collapse-dirs 3
               treemacs-use-filewatch-mode t
               )
     html
     ;; (github-copilot
     ;;  :variables
     ;;  copilot-major-mode-alist '()
     ;;  github-copilot-enable-commit-messages nil)
     (spacemacs-layouts
      :variables
      spacemacs-layouts-restrict-spc-tab t
      persp-autokill-buffer-on-remove t)
     ;; ----------------------------------------------------------------
     ;; Example of useful layers you may want to use right away.
     ;; Uncomment some layer names and press `SPC f e R' (Vim style) or
     ;; `M-m f e R' (Emacs style) to install them.
     ;; ----------------------------------------------------------------
     github-copilot
     (auto-completion
      :variables
      auto-completion-enable-sort-by-usage t
      auto-completion-enable-snippets-in-popup t)
     ;; better-defaults

     (osx :variables
          mac-system-move-file-to-trash-use-finder nil)
     emacs-lisp
     (git :variables
          ;; tell Magit to only automatically refresh the current Magit buffer,
          ;; but not the status buffer. If you do that, then the status buffer is only
          ;; refreshed automatically if it is the current buffer.
          ;; https://magit.vc/manual/magit/Performance.html#Performance
          magit-diff-highlight-indentation nil
          magit-diff-highlight-trailing nil
          magit-diff-highlight-hunk-body nil
          magit-diff-refine-hunk nil
          magit-refresh-status-buffer t
          ;; start with cursor on head section
          magit-status-initial-section nil
          ;; to see only 2-panes in the diff-window instead of 3
          magit-ediff-dwim-show-on-hunks t
          ;; to see the diff by words not whole lines
          magit-diff-refine-hunk nil
          )
     (llm-client :variables
                 gptel-default-mode 'org-mode
                 llm-client-enable-gptel t)
     (ivy :variables
          ivy-enable-advanced-buffer-information nil
          ivy-enable-icons nil)
     ;; (compleseus
     ;;  :variables
     ;;  compleseus-engine 'selectrum
     ;;  )
     ;; lsp
     (markdown :variables
               ;; hide-urls runs markdown--fontify-table-alignment on every |.
               ;; That scan calls markdown-inline-code-at-pos per pipe and hangs
               ;; TTY edits in files with large GFM tables.
               markdown-hide-urls nil
               markdown-live-preview-engine 'vmd)
     multiple-cursors
     pdf
     (org :variables
          ;; experimental
          org-enable-appear-support nil
          org-enable-sticky-header nil
          org-enable-modern-support nil

          ;; org-descriptive-links nil
          org-fontify-emphasized-text t
          ;; Select headings up 10 level as candiates for org-refile command. It applies to all the headings in the same file.
          org-refile-targets '((nil :maxlevel . 10))
          org-download-method 'attach
          org-download-timestamp t
          org-enable-bootstrap-support nil
          org-agenda-files '("~/Documents/work-journal/")

          ;; when set to 't' makes editing headings very slow
          org-startup-indented t

          org-agenda-sorting-strategy '((agenda deadline-up scheduled-up)
                                        (todo urgency-down category-keep)
                                        (tags urgency-down category-keep)
                                        (search category-keep))
          org-hide-emphasis-markers t
          org-cycle-separator-lines -1
          org-fontify-whole-heading-lines t
          org-blank-before-new-entry '(
                                       (heading . nil)
                                       (plain-list-item . nil))
          org-export-babel-evaluate nil
          org-src-preserve-indentation t
          org-log-done (quote time)
          org-log-into-drawer t
          org-log-state-notes-insert-after-drawers nil
          ;; Syntax highlighting in #+BEGIN_SRC blocks
          org-src-fontify-natively t
          ;; Don't prompt before running code in org
          org-confirm-babel-evaluate nil
          org-todo-keywords
          '((sequence "TODO(t)" "ONGO(o)" "WAIT(w@)" "REVIEW" "|" "DONE(d@)")
            (sequence "|" "PUFF(p@)"))
          org-todo-keyword-faces
          '(("ONGO" . "blue")
            ("DONE" . "green"))
          org-capture-templates
          '(("t" "Todo" entry (file+headline "~/gsync-docs/today.org" "Tasks")
             "* TODO %?\nEntered on %U\n  %i")
            ("w" "Work Journal" entry (file+headline capture-weekly-file "Weekly")
             "* %?\n %i"
             :prepend t)
            ("j" "Journal" entry (file+datetree "~/gsync-docs/today.org")
             "* %?\n %i")
            ("s" "Story" entry (file+headline capture-weekly-file "Stories")
             "* TODO %?\n  %U\n  %a\n  %i" :empty-lines 1)
            ("a" "Action item" entry (file+headline capture-weekly-file "Weekly") "WAIT * %?\n:PROPERTIES:\n:WAITING_ON: %^{Who owns this?}\n:END:\n %i %U" :tree-type week)
            ("e" "Team log" item (file+headline capture-weekly-file "Team log") "- %U %?" :prepend t)
            ("m" "Work Meeting"
             entry (file+headline capture-weekly-file "Weekly")
             "* TODO %^{What are we discussing?} %^G \n%U\n- Attendees: %^{Attendees}\n%?"
             :prepend t
             :time-prompt t)
            )
          )
     (shell :variables
            shell-default-height 30
            shell-default-shell 'vterm
            shell-default-position 'bottom)
     ;; James Cherti terminal performance settings for vterm/eat/term.
     ;; See okf/architecture/term-speed-layer.md
     sp-term-speed
     ;; Claude, Codex and OpenCode in native buffers.
     ;; See okf/architecture/agent-shell-layer.md
     sp-agentic
     sp-markdown-reader
     ;; spell-checking
     syntax-checking
     ;; version-control

     (typescript :variables
                 typescript-linter 'eslint
                 typescript-fmt-tool 'prettier
                 typescript-fmt-on-save t
                 ;; typescript-backend 'tide
                 typescript-backend 'lsp
                 typescript-indent-level 4
                 lsp-javascript-implicit-project-config-experimental-decorators t
                 lsp-clients-typescript-prefer-use-project-ts-server t
                 )
     ;; neotree
     (tree-sitter :variables
                  ;; spacemacs-tree-sitter-hl-black-list '(js2-mode rjsx-mode)
                  tree-sitter-syntax-highlight-enable t
                  tree-sitter-fold-enable nil
                  tree-sitter-fold-indicators-enable nil)
     (python :variables
             python-backend 'lsp
             python-lsp-server 'pyright
             lsp-pyright-langserver-command "basedpyright"
             python-enable-tools '(uv)))


   ;; List of additional packages that will be installed without being wrapped
   ;; in a layer (generally the packages are installed only and should still be
   ;; loaded using load/require/use-package in the user-config section below in
   ;; this file). If you need some configuration for these packages, then
   ;; consider creating a layer. You can also put the configuration in
   ;; `dotspacemacs/user-config'. To use a local version of a package, use the
   ;; `:location' property: '(your-package :location "~/path/to/your-package/")
   ;; Also include the dependencies as they will not be resolved automatically.
   dotspacemacs-additional-packages '(
                                      markdown-mode
                                      vs-light-theme
                                      doric-themes
                                      paper-theme
                                      naysayer-theme
                                      cue-mode
                                      ;; hyperbole
                                      ;; based on https://github.com/d12frosted/environment/blob/master/emacs/lisp/init-ui.el
                                      fontaine
                                      fancy-compilation
                                      spacious-padding
                                      org-superstar
                                      exec-path-from-shell
                                      direnv
                                      jest-test-mode
                                      ob-restclient
                                      ob-graphql
                                      pbcopy
                                      mermaid-mode
                                      ;; https://github.com/borkdude/cljbang.el
                                      (cljbang :location (recipe :fetcher github :repo "borkdude/cljbang.el"))
                                      ;; https://github.com/agzam/remoto.el
                                      ;; Read-only /github: filesystem. Needs ghub, already installed with Magit.
                                      (remoto :location (recipe :fetcher github :repo "agzam/remoto.el")))

   ;; A list of packages that cannot be updated.
   dotspacemacs-frozen-packages '()

   ;; A list of packages that will not be installed and loaded.
   dotspacemacs-excluded-packages '(
                                    code-review)

   ;; Defines the behaviour of Spacemacs when installing packages.
   ;; Possible values are `used-only', `used-but-keep-unused' and `all'.
   ;; `used-only' installs only explicitly used packages and deletes any unused
   ;; packages as well as their unused dependencies. `used-but-keep-unused'
   ;; installs only the used packages but won't delete unused ones. `all'
   ;; installs *all* packages supported by Spacemacs and never uninstalls them.
   ;; (default is `used-only')
   dotspacemacs-install-packages 'used-only))

(defun dotspacemacs/init ()
  "Initialization:
This function is called at the very beginning of Spacemacs startup,
before layer configuration.
It should only modify the values of Spacemacs settings."
  ;; This setq-default sexp is an exhaustive list of all the supported
  ;; spacemacs settings.
  (setq-default
   ;; Maximum allowed time in seconds to contact an ELPA repository.
   ;; (default 5)
   dotspacemacs-elpa-timeout 5

   ;; Set `gc-cons-threshold' and `gc-cons-percentage' when startup finishes.
   ;; This is an advanced option and should not be changed unless you suspect
   ;; performance issues due to garbage collection operations.
   ;; (default '(100000000 0.1))
   dotspacemacs-gc-cons '(100000000 0.1)

   ;; Set `read-process-output-max' when startup finishes.
   ;; This defines how much data is read from a foreign process.
   ;; Setting this >= 1 MB should increase performance for lsp servers
   ;; in emacs 27.
   ;; (default (* 1024 1024))
   dotspacemacs-read-process-output-max (* 1024 1024)

   ;; If non-nil then Spacelpa repository is the primary source to install
   ;; a locked version of packages. If nil then Spacemacs will install the
   ;; latest version of packages from MELPA. Spacelpa is currently in
   ;; experimental state please use only for testing purposes.
   ;; (default nil)
   dotspacemacs-use-spacelpa nil

   ;; If non-nil then verify the signature for downloaded Spacelpa archives.
   ;; (default t)
   dotspacemacs-verify-spacelpa-archives t

   ;; If non-nil then spacemacs will check for updates at startup
   ;; when the current branch is not `develop'. Note that checking for
   ;; new versions works via git commands, thus it calls GitHub services
   ;; whenever you start Emacs. (default nil)
   dotspacemacs-check-for-update nil

   ;; If non-nil, a form that evaluates to a package directory. For example, to
   ;; use different package directories for different Emacs versions, set this
   ;; to `emacs-version'. (default 'emacs-version)
   dotspacemacs-elpa-subdirectory 'emacs-version

   ;; One of `vim', `emacs' or `hybrid'.
   ;; `hybrid' is like `vim' except that `insert state' is replaced by the
   ;; `hybrid state' with `emacs' key bindings. The value can also be a list
   ;; with `:variables' keyword (similar to layers). Check the editing styles
   ;; section of the documentation for details on available variables.
   ;; (default 'vim)
   dotspacemacs-editing-style 'vim

   ;; If non-nil show the version string in the Spacemacs buffer. It will
   ;; appear as (spacemacs version)@(emacs version)
   ;; (default t)
   dotspacemacs-startup-buffer-show-version t

   ;; Specify the startup banner. Default value is `official', it displays
   ;; the official spacemacs logo. An integer value is the index of text
   ;; banner, `random' chooses a random text banner in `core/banners'
   ;; directory. A string value must be a path to an image format supported
   ;; by your Emacs build.
   ;; If the value is nil then no banner is displayed. (default 'official)
   dotspacemacs-startup-banner 'official

   ;; Scale factor controls the scaling (size) of the startup banner. Default
   ;; value is `auto' for scaling the logo automatically to fit all buffer
   ;; contents, to a maximum of the full image height and a minimum of 3 line
   ;; heights. If set to a number (int or float) it is used as a constant
   ;; scaling factor for the default logo size.
   dotspacemacs-startup-banner-scale 'auto

   ;; List of items to show in startup buffer or an association list of
   ;; the form `(list-type . list-size)`. If nil then it is disabled.
   ;; Possible values for list-type are:
   ;; `recents' `recents-by-project' `bookmarks' `projects' `agenda' `todos'.
   ;; List sizes may be nil, in which case
   ;; `spacemacs-buffer-startup-lists-length' takes effect.
   ;; The exceptional case is `recents-by-project', where list-type must be a
   ;; pair of numbers, e.g. `(recents-by-project . (7 .  5))', where the first
   ;; number is the project limit and the second the limit on the recent files
   ;; within a project.
   dotspacemacs-startup-lists '((recents . 5)
                                (projects . 7))

   ;; True if the home buffer should respond to resize events. (default t)
   dotspacemacs-startup-buffer-responsive t

   ;; Show numbers before the startup list lines. (default t)
   dotspacemacs-show-startup-list-numbers t

   ;; The minimum delay in seconds between number key presses. (default 0.4)
   dotspacemacs-startup-buffer-multi-digit-delay 0.4

   ;; If non-nil, show file icons for entries and headings on Spacemacs home buffer.
   ;; This has no effect in terminal or if "nerd-icons" package or the font
   ;; is not installed. (default nil)
   dotspacemacs-startup-buffer-show-icons nil

   ;; Default major mode for a new empty buffer. Possible values are mode
   ;; names such as `text-mode'; and `nil' to use Fundamental mode.
   ;; (default `text-mode')
   dotspacemacs-new-empty-buffer-major-mode 'text-mode

   ;; Default major mode of the scratch buffer (default `text-mode')
   dotspacemacs-scratch-mode 'text-mode

   ;; If non-nil, *scratch* buffer will be persistent. Things you write down in
   ;; *scratch* buffer will be saved and restored automatically.
   dotspacemacs-scratch-buffer-persistent nil

   ;; If non-nil, `kill-buffer' on *scratch* buffer
   ;; will bury it instead of killing.
   dotspacemacs-scratch-buffer-unkillable nil

   ;; Initial message in the scratch buffer, such as "Welcome to Spacemacs!"
   ;; (default nil)
   dotspacemacs-initial-scratch-message nil

   ;; List of themes, the first of the list is loaded when spacemacs starts.
   ;; Press `SPC T n' to cycle to the next theme in the list (works great
   ;; with 2 themes variants, one dark and one light). A theme from external
   ;; package can be defined with `:package', or a theme can be defined with
   ;; `:location' to download the theme package, refer the themes section in
   ;; DOCUMENTATION.org for the full theme specifications.
   dotspacemacs-themes '(
                         (writer :location local :package writer)
                         (writer-dark :location local :package writer-dark)
                         leuven-dark
                         paper
                         tango
                         (doric-almond :package doric-themes)
                         naysayer
                         vs-light
                         leuven
                         doom-acario-light
                         modus-operandi
                         spacemacs-light
                         default
                         doom-monokai-classic
                         doom-opera-light
                         spacemacs-dark)

   ;; Set the theme for the Spaceline. Supported themes are `spacemacs',
   ;; `all-the-icons', `custom', `doom', `vim-powerline' and `vanilla'. The
   ;; first three are spaceline themes. `doom' is the doom-emacs mode-line.
   ;; `vanilla' is default Emacs mode-line. `custom' is a user defined themes,
   ;; refer to the DOCUMENTATION.org for more info on how to create your own
   ;; spaceline theme. Value can be a symbol or list with additional properties.
   ;; (default '(spacemacs :separator wave :separator-scale 1.5))
   dotspacemacs-mode-line-theme '(vanilla :separator none :separator-scale 1.5)

   ;; If non-nil the cursor color matches the state color in GUI Emacs.
   ;; (default t)
   dotspacemacs-colorize-cursor-according-to-state t

   ;; Default font or prioritized list of fonts. This setting has no effect when
   ;; running Emacs in terminal. The font set here will be used for default and
   ;; fixed-pitch faces. The `:size' can be specified as
   ;; a non-negative integer (pixel size), or a floating-point (point size).
   ;; Point size is recommended, because it's device independent. (default 10.0)
   dotspacemacs-default-font `(,(my/font-family :fixed)
                               :size ,(float my/gui-mono-font-size)
                               :weight normal
                               :width normal)

   ;; Default icons font, it can be `all-the-icons' or `nerd-icons'.
   dotspacemacs-default-icons-font 'all-the-icons

   ;; The leader key (default "SPC")
   dotspacemacs-leader-key ","

   ;; The key used for Emacs commands `M-x' (after pressing on the leader key).
   ;; (default "SPC")
   dotspacemacs-emacs-command-key "SPC"

   ;; The key used for Vim Ex commands (default ":")
   dotspacemacs-ex-command-key ":"

   ;; The leader key accessible in `emacs state' and `insert state'
   ;; (default "M-m")
   dotspacemacs-emacs-leader-key "M-m"

   ;; Major mode leader key is a shortcut key which is the equivalent of
   ;; pressing `<leader> m`. Set it to `nil` to disable it. (default ",")
   dotspacemacs-major-mode-leader-key "SPC"

   dotspacemacs-emacs-command-key ":"

   ;; Major mode leader key accessible in `emacs state' and `insert state'.
   ;; (default "C-M-m" for terminal mode, "M-<return>" for GUI mode).
   ;; Thus M-RET should work as leader key in both GUI and terminal modes.
   ;; C-M-m also should work in terminal mode, but not in GUI mode.
   dotspacemacs-major-mode-emacs-leader-key (if window-system "M-<return>" "C-M-m")

   ;; These variables control whether separate commands are bound in the GUI to
   ;; the key pairs `C-i', `TAB' and `C-m', `RET'.
   ;; Setting it to a non-nil value, allows for separate commands under `C-i'
   ;; and TAB or `C-m' and `RET'.
   ;; In the terminal, these pairs are generally indistinguishable, so this only
   ;; works in the GUI. (default nil)
   dotspacemacs-distinguish-gui-tab nil

   ;; Name of the default layout (default "Default")
   dotspacemacs-default-layout-name "Default"

   ;; If non-nil the default layout name is displayed in the mode-line.
   ;; (default nil)
   dotspacemacs-display-default-layout nil

   ;; If non-nil then the last auto saved layouts are resumed automatically upon
   ;; start. (default nil)
   dotspacemacs-auto-resume-layouts nil

   ;; If non-nil, auto-generate layout name when creating new layouts. Only has
   ;; effect when using the "jump to layout by number" commands. (default nil)
   dotspacemacs-auto-generate-layout-names nil

   ;; Size (in MB) above which spacemacs will prompt to open the large file
   ;; literally to avoid performance issues. Opening a file literally means that
   ;; no major mode or minor modes are active. (default is 1)
   dotspacemacs-large-file-size 1

   ;; Location where to auto-save files. Possible values are `original' to
   ;; auto-save the file in-place, `cache' to auto-save the file to another
   ;; file stored in the cache directory and `nil' to disable auto-saving.
   ;; (default 'cache)
   dotspacemacs-auto-save-file-location 'cache

   ;; Maximum number of rollback slots to keep in the cache. (default 5)
   dotspacemacs-max-rollback-slots 5

   ;; If non-nil, the paste transient-state is enabled. While enabled, after you
   ;; paste something, pressing `C-j' and `C-k' several times cycles through the
   ;; elements in the `kill-ring'. (default nil)
   dotspacemacs-enable-paste-transient-state nil

   ;; Which-key delay in seconds. The which-key buffer is the popup listing
   ;; the commands bound to the current keystroke sequence. (default 0.4)
   dotspacemacs-which-key-delay 0.4

   ;; Which-key frame position. Possible values are `right', `bottom' and
   ;; `right-then-bottom'. right-then-bottom tries to display the frame to the
   ;; right; if there is insufficient space it displays it at the bottom.
   ;; It is also possible to use a posframe with the following cons cell
   ;; `(posframe . position)' where position can be one of `center',
   ;; `top-center', `bottom-center', `top-left-corner', `top-right-corner',
   ;; `top-right-corner', `bottom-left-corner' or `bottom-right-corner'
   ;; (default 'bottom)
   dotspacemacs-which-key-position 'bottom

   ;; Control where `switch-to-buffer' displays the buffer. If nil,
   ;; `switch-to-buffer' displays the buffer in the current window even if
   ;; another same-purpose window is available. If non-nil, `switch-to-buffer'
   ;; displays the buffer in a same-purpose window even if the buffer can be
   ;; displayed in the current window. (default nil)
   dotspacemacs-switch-to-buffer-prefers-purpose nil

   ;; Whether side windows (such as those created by treemacs or neotree)
   ;; are kept or minimized by `spacemacs/toggle-maximize-window' (SPC w m).
   ;; (default t)
   dotspacemacs-maximize-window-keep-side-windows t

   ;; If nil, no load-hints enabled. If t, enable the `load-hints' which will
   ;; put the most likely path on the top of `load-path' to reduce walking
   ;; through the whole `load-path'. It's an experimental feature to speedup
   ;; Spacemacs on Windows. Refer the FAQ.org "load-hints" session for details.
   dotspacemacs-enable-load-hints nil

   ;; If t, enable the `package-quickstart' feature to avoid full package
   ;; loading, otherwise no `package-quickstart' attemption (default nil).
   ;; Refer the FAQ.org "package-quickstart" section for details.
   dotspacemacs-enable-package-quickstart nil

   ;; If non-nil a progress bar is displayed when spacemacs is loading. This
   ;; may increase the boot time on some systems and emacs builds, set it to
   ;; nil to boost the loading time. (default t)
   dotspacemacs-loading-progress-bar t

   ;; If non-nil the frame is fullscreen when Emacs starts up. (default nil)
   ;; (Emacs 24.4+ only)
   dotspacemacs-fullscreen-at-startup nil

   ;; If non-nil `spacemacs/toggle-fullscreen' will not use native fullscreen.
   ;; Use to disable fullscreen animations in OSX. (default nil)
   dotspacemacs-fullscreen-use-non-native nil

   ;; If non-nil the frame is maximized when Emacs starts up.
   ;; Takes effect only if `dotspacemacs-fullscreen-at-startup' is nil.
   ;; (default t) (Emacs 24.4+ only)
   dotspacemacs-maximized-at-startup t

   ;; If non-nil the frame is undecorated when Emacs starts up. Combine this
   ;; variable with `dotspacemacs-maximized-at-startup' to obtain fullscreen
   ;; without external boxes. Also disables the internal border. (default nil)
   dotspacemacs-undecorated-at-startup nil

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's active or selected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-active-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's inactive or deselected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-inactive-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes the
   ;; transparency level of a frame background when it's active or selected. Transparency
   ;; can be toggled through `toggle-background-transparency'. (default 90)
   dotspacemacs-background-transparency 90

   ;; If non-nil show the titles of transient states. (default t)
   dotspacemacs-show-transient-state-title t

   ;; If non-nil show the color guide hint for transient state keys. (default t)
   dotspacemacs-show-transient-state-color-guide t

   ;; If non-nil unicode symbols are displayed in the mode line.
   ;; If you use Emacs as a daemon and wants unicode characters only in GUI set
   ;; the value to quoted `display-graphic-p'. (default t)
   dotspacemacs-mode-line-unicode-symbols t

   ;; If non-nil smooth scrolling (native-scrolling) is enabled. Smooth
   ;; scrolling overrides the default behavior of Emacs which recenters point
   ;; when it reaches the top or bottom of the screen. (default t)
   dotspacemacs-smooth-scrolling t

   ;; Show the scroll bar while scrolling. The auto hide time can be configured
   ;; by setting this variable to a number. (default t)
   dotspacemacs-scroll-bar-while-scrolling t

   ;; Control line numbers activation.
   ;; If set to `t', `relative' or `visual' then line numbers are enabled in all
   ;; `prog-mode' and `text-mode' derivatives. If set to `relative', line
   ;; numbers are relative. If set to `visual', line numbers are also relative,
   ;; but only visual lines are counted. For example, folded lines will not be
   ;; counted and wrapped lines are counted as multiple lines.
   ;; This variable can also be set to a property list for finer control:
   ;; '(:relative nil
   ;;   :visual nil
   ;;   :disabled-for-modes dired-mode
   ;;                       doc-view-mode
   ;;                       markdown-mode
   ;;                       org-mode
   ;;                       pdf-view-mode
   ;;                       text-mode
   ;;   :size-limit-kb 1000)
   ;; When used in a plist, `visual' takes precedence over `relative'.
   ;; (default nil)
   dotspacemacs-line-numbers nil

   ;; Code folding method. Possible values are `evil', `origami' and `vimish'.
   ;; (default 'evil)
   dotspacemacs-folding-method 'evil

   ;; If non-nil and `dotspacemacs-activate-smartparens-mode' is also non-nil,
   ;; `smartparens-strict-mode' will be enabled in programming modes.
   ;; (default nil)
   dotspacemacs-smartparens-strict-mode nil

   ;; If non-nil smartparens-mode will be enabled in programming modes.
   ;; (default t)
   dotspacemacs-activate-smartparens-mode t

   ;; If non-nil pressing the closing parenthesis `)' key in insert mode passes
   ;; over any automatically added closing parenthesis, bracket, quote, etc...
   ;; This can be temporary disabled by pressing `C-q' before `)'. (default nil)
   dotspacemacs-smart-closing-parenthesis nil

   ;; Select a scope to highlight delimiters. Possible values are `any',
   ;; `current', `all' or `nil'. Default is `all' (highlight any scope and
   ;; emphasis the current one). (default 'all)
   dotspacemacs-highlight-delimiters 'all

   ;; If non-nil, start an Emacs server if one is not already running.
   ;; (default nil)
   dotspacemacs-enable-server t

   ;; Set the emacs server socket location.
   ;; If nil, uses whatever the Emacs default is, otherwise a directory path
   ;; like \"~/.emacs.d/server\". It has no effect if
   ;; `dotspacemacs-enable-server' is nil.
   ;; (default nil)
   dotspacemacs-server-socket-dir nil

   ;; If non-nil, advise quit functions to keep server open when quitting.
   ;; (default nil)
   dotspacemacs-persistent-server nil

   ;; List of search tool executable names. Spacemacs uses the first installed
   ;; tool of the list. Supported tools are `rg', `ag', `pt', `ack' and `grep'.
   ;; (default '("rg" "ag" "pt" "ack" "grep"))
   ;; dotspacemacs-search-tools '("rg" "ag" "pt" "ack" "grep")

   ;; The backend used for undo/redo functionality. Possible values are
   ;; `undo-fu', `undo-redo' and `undo-tree' see also `evil-undo-system'.
   ;; Note that saved undo history does not get transferred when changing
   ;; your undo system. The default is currently `undo-fu' as `undo-tree'
   ;; is not maintained anymore and `undo-redo' is very basic."
   dotspacemacs-undo-system 'undo-fu

   ;; Format specification for setting the frame title.
   ;; %a - the `abbreviated-file-name', or `buffer-name'
   ;; %t - `projectile-project-name'
   ;; %I - `invocation-name'
   ;; %S - `system-name'
   ;; %U - contents of $USER
   ;; %b - buffer name
   ;; %f - visited file name
   ;; %F - frame name
   ;; %s - process status
   ;; %p - percent of buffer above top of window, or Top, Bot or All
   ;; %P - percent of buffer above bottom of window, perhaps plus Top, or Bot or All
   ;; %m - mode name
   ;; %n - Narrow if appropriate
   ;; %z - mnemonics of buffer, terminal, and keyboard coding systems
   ;; %Z - like %z, but including the end-of-line format
   ;; If nil then Spacemacs uses default `frame-title-format' to avoid
   ;; performance issues, instead of calculating the frame title by
   ;; `spacemacs/title-prepare' all the time.
   ;; (default "%I@%S")
   dotspacemacs-frame-title-format "%I@%S"

   ;; Format specification for setting the icon title format
   ;; (default nil - same as frame-title-format)
   dotspacemacs-icon-title-format nil

   ;; Color highlight trailing whitespace in all prog-mode and text-mode derived
   ;; modes such as c++-mode, python-mode, emacs-lisp, html-mode, rst-mode etc.
   ;; (default t)
   dotspacemacs-show-trailing-whitespace t

   ;; Delete whitespace while saving buffer. Possible values are `all'
   ;; to aggressively delete empty line and long sequences of whitespace,
   ;; `trailing' to delete only the whitespace at end of lines, `changed' to
   ;; delete only whitespace for changed lines or `nil' to disable cleanup.
   ;; The variable `global-spacemacs-whitespace-cleanup-modes' controls
   ;; which major modes have whitespace cleanup enabled or disabled
   ;; by default.
   ;; (default nil)
   dotspacemacs-whitespace-cleanup nil

   ;; If non-nil activate `clean-aindent-mode' which tries to correct
   ;; virtual indentation of simple modes. This can interfere with mode specific
   ;; indent handling like has been reported for `go-mode'.
   ;; If it does deactivate it here.
   ;; (default t)
   dotspacemacs-use-clean-aindent-mode t

   ;; Accept SPC as y for prompts if non-nil. (default nil)
   dotspacemacs-use-SPC-as-y nil

   ;; If non-nil shift your number row to match the entered keyboard layout
   ;; (only in insert state). Currently supported keyboard layouts are:
   ;; `qwerty-us', `qwertz-de' and `querty-ca-fr'.
   ;; New layouts can be added in `spacemacs-editing' layer.
   ;; (default nil)
   dotspacemacs-swap-number-row nil

   ;; Either nil or a number of seconds. If non-nil zone out after the specified
   ;; number of seconds. (default nil)
   dotspacemacs-zone-out-when-idle nil

   ;; Run `spacemacs/prettify-org-buffer' when
   ;; visiting README.org files of Spacemacs.
   ;; (default nil)
   dotspacemacs-pretty-docs nil

   ;; If nil the home buffer shows the full path of agenda items
   ;; and todos. If non-nil only the file name is shown.
   dotspacemacs-home-shorten-agenda-source nil

   ;; If non-nil then byte-compile some of Spacemacs files.
   dotspacemacs-byte-compile nil))

(defun dotspacemacs/user-env ()
  "Environment variables setup.
This function defines the environment variables for your Emacs session. By
default it calls `spacemacs/load-spacemacs-env' which loads the environment
variables declared in `~/.spacemacs.env' or `~/.spacemacs.d/.spacemacs.env'.
See the header of this file for more information."
  (spacemacs/load-spacemacs-env)
  )

(defun dotspacemacs/user-init ()
  "Initialization for user code:
This function is called immediately after `dotspacemacs/init', before layer
configuration.
It is mostly for variables that should be set before packages are loaded.
If you are unsure, try setting them in `dotspacemacs/user-config' first."
  ;; macOS bsdtar embeds AppleDouble `._*' entries for any file carrying an
  ;; xattr (git clones get `com.apple.provenance'). quelpa's git-recipe
  ;; packages ship such files, and Emacs's `package-tar-file-info' blindly
  ;; trusts the first tar entry as the package's top-level directory, so an
  ;; AppleDouble entry there breaks package installation with
  ;; "(wrong-type-argument arrayp nil)". Must be set before quelpa builds
  ;; any package, hence here rather than `user-config'.
  (setenv "COPYFILE_DISABLE" "1")

  ;; paper-theme writes the background into `defconst' when the file loads.
  ;; This function runs before `spacemacs/load-default-theme', so the advice
  ;; is active while those constants are built. `paper-grey' is `#FAFAFA',
  ;; near white. `my/paper-background' is the warm paper tone.
  (defun my/paper-colour-warm (orig identifier)
    (if (eq identifier 'paper-grey)
        my/paper-background
      (funcall orig identifier)))
  (advice-add 'paper-colour :around #'my/paper-colour-warm)

  ;; Ubuntu 25.10 ships uutils coreutils, so `ls' is the Rust rewrite and
  ;; prints no "GNU" in --version. Dired's --dired, --group-directories-first,
  ;; and `dired-quick-sort' all need GNU ls. GNU builds keep prefixed names:
  ;; `gnuls' from Ubuntu's gnu-coreutils, `gls' from Homebrew coreutils.
  ;; Must run before layer config calls `dired-quick-sort-setup'.
  (setq insert-directory-program
        (or (seq-find
             (lambda (candidate)
               (when-let* ((path (executable-find candidate)))
                 (with-temp-buffer
                   (ignore-errors
                     (call-process path nil t nil "--version")
                     (string-match-p "GNU" (buffer-string))))))
             '("gnuls" "gls" "ls"))
            insert-directory-program))

  (setq-default
   line-spacing 7

   ;; Backups
   backup-directory-alist `((".*" . ,temporary-file-directory))
   auto-save-file-name-transforms `((".*" ,temporary-file-directory t))
   backup-by-copying nil
   delete-old-versions t
   kept-new-versions 6
   kept-old-versions 2
   make-backup-files nil

   ;; Evil
   evil-want-C-i-jump nil
   ;; do not put replaced text in clipboard
   evil-kill-on-visual-paste nil

   ;; Whitespace mode
   whitespace-style '(face tabs tab-mark newline-mark)
   whitespace-display-mappings
   '((newline-mark 10 [172 10])
     (tab-mark 9 [9655 9]))
   )
  (setq
   ;; Miscellaneous
   require-final-newline t
   x-select-enable-clipboard t
   undo-tree-auto-save-history nil
   )

  ;; Smartparens 1.11 predates Emacs 32's explicit Lisp dialect warning.
  ;; Suppress it only for that third-party package's files.
  (require 'warnings)
  (dolist (file (file-expand-wildcards
                 (expand-file-name
                  "elpa/*/*/smartparens-*/*.el" user-emacs-directory)))
    (add-to-list 'warning-suppress-log-types
                 `(files missing-lexbind-cookie
                         ,(abbreviate-file-name file))))

  ;; Emacs 32 warns when loading generated Elisp without an explicit dialect.
  ;; Keep company-statistics' cache valid across both loading and rewriting.
  (defun my/company-statistics-ensure-cache-cookie (&rest _)
    (when (and (boundp 'company-statistics-file)
               (file-exists-p company-statistics-file))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally company-statistics-file)
        (unless (looking-at-p ";;; -\\*- lexical-binding: t; -\\*-")
          (goto-char (point-min))
          (insert ";;; -*- lexical-binding: t; -*-\n")
          (let ((coding-system-for-write 'binary))
            (write-region nil nil company-statistics-file nil 'silent))))))
  (with-eval-after-load 'company-statistics
    (unless (advice-member-p #'my/company-statistics-ensure-cache-cookie
                             'company-statistics--load)
      (advice-add 'company-statistics--load :before
                  #'my/company-statistics-ensure-cache-cookie))
    (unless (advice-member-p #'my/company-statistics-ensure-cache-cookie
                             'company-statistics--save)
      (advice-add 'company-statistics--save :after
                  #'my/company-statistics-ensure-cache-cookie)))
  )

(defface my/ts-signature-type-face
  '((t (:slant italic :inherit default :underline t)))
  "Face for types in TS signatures only.")

(defun my/xref-ignore-test-files (xref)
  "Return non-nil if XREF should be kept."
  (let* ((loc  (xref-item-location xref))
         (path (xref-location-group loc)))
    (not (and (stringp path)
              (string-match-p "/__tests__/" path)))))

(defun my/xref--filter-alist (alist)
  (mapcar (lambda (cell)
            (cons (car cell)
                  (seq-filter #'my/xref-ignore-test-files (cdr cell))))
          alist))

(defun my/xref-find-references (&optional arg)
  "Find references. With prefix ARG (C-u), omit __tests__/ (and tests/)."
  (interactive "P")
  (let* ((backend (xref-find-backend))
         (id (xref-backend-identifier-at-point backend))
         (orig-show xref-show-xrefs-function))
    (when arg
      (setq xref-show-xrefs-function
            (lambda (fetcher alist)
              (funcall orig-show fetcher (my/xref--filter-alist alist)))))
    (xref-find-references id)))

;; vv/syllabus

(defgroup vv/syllabus nil
  "Persistent syllabus capture."
  :group 'tools)

(defcustom vv/syllabus-directory (expand-file-name "~/.emacs.d/syllabus/")
  "Directory where syllabus capture files are stored."
  :type 'directory)

(defvar vv/syllabus-current-file nil
  "Absolute path to the current syllabus capture file.")

(defconst vv/syllabus-blocked-root
  (expand-file-name "~/proj/")
  "Do not capture syllabus content from trees under this directory.")

(defun vv/syllabus--blocked-buffer-p ()
  (and buffer-file-name
       (string-prefix-p vv/syllabus-blocked-root
                        (expand-file-name buffer-file-name))))

(defun vv/syllabus--ensure-dir ()
  (unless (file-directory-p vv/syllabus-directory)
    (make-directory vv/syllabus-directory t)))

(defun vv/syllabus--project-root ()
  "Return project root if Projectile is available and we are in a project; else nil."
  (when (featurep 'projectile)
    (ignore-errors
      (let ((root (projectile-project-root)))
        (when (and root (file-directory-p root))
          (file-truename root))))))

(defun vv/syllabus--path-for-pos (pos)
  "Return (DISPLAY-PATH . LINE) for POS.
DISPLAY-PATH is relative to project root if available, else absolute."
  (let* ((file (or (buffer-file-name) (buffer-name)))
         (line (line-number-at-pos pos)))
    (if (and (buffer-file-name) (vv/syllabus--project-root))
        (cons (file-relative-name (buffer-file-name) (vv/syllabus--project-root)) line)
      (cons file line))))

(defun vv/syllabus--sanitize (s)
  "Make S safe for filenames."
  (let ((out (downcase (or s "misc"))))
    (setq out (replace-regexp-in-string "[^a-z0-9._-]+" "-" out))
    (replace-regexp-in-string "-+" "-" out)))

(defun vv/syllabus--default-file-name ()
  "Generate a new capture filename based on project (if any) + timestamp."
  (vv/syllabus--ensure-dir)
  (let* ((root (vv/syllabus--project-root))
         (proj (if root (file-name-nondirectory (directory-file-name root)) "no-project"))
         (stamp (format-time-string "%Y%m%d-%H%M%S"))
         (name (format "%s-%s.org" (vv/syllabus--sanitize proj) stamp)))
    (expand-file-name name vv/syllabus-directory)))

(defun vv/syllabus-set-current-file (path)
  "Set PATH as current syllabus file (create if missing)."
  (interactive "FSet current syllabus file: ")
  (vv/syllabus--ensure-dir)
  (setq vv/syllabus-current-file (expand-file-name path))
  (unless (file-exists-p vv/syllabus-current-file)
    (with-temp-buffer
      (insert (format "#+title: Syllabus (%s)\n\n" (file-name-base vv/syllabus-current-file)))
      (write-file vv/syllabus-current-file)))
  (message "Syllabus current file: %s" vv/syllabus-current-file))

(defun vv/syllabus-new-file (&optional make-current)
  "Create a new syllabus file in `vv/syllabus-directory`.
If MAKE-CURRENT is non-nil (or called interactively), set it as current."
  (interactive "p")
  (let ((path (vv/syllabus--default-file-name)))
    (with-temp-buffer
      (insert (format "#+title: Syllabus (%s)\n\n" (format-time-string "%Y-%m-%d %H:%M:%S")))
      (let ((root (vv/syllabus--project-root)))
        (when root
          (insert (format "# Project: %s\n\n" root))))
      (write-file path))
    (when make-current
      (setq vv/syllabus-current-file path))
    (message "Created syllabus file: %s%s"
             path (if make-current " (current)" ""))))

(defun vv/syllabus-append-region (beg end)
  "Append selected region as an Org heading with an example block."
  (interactive "r")
  (when (vv/syllabus--blocked-buffer-p)
    (user-error "Syllabus capture is disabled for files under ~/proj/"))
  (unless (and vv/syllabus-current-file
               (file-writable-p vv/syllabus-current-file))
    (vv/syllabus-new-file t))

  (let* ((loc  (vv/syllabus--path-for-pos beg))
         (path (car loc))
         (line (cdr loc))
         (heading (format "%s:%d" path line))
         (text (buffer-substring-no-properties beg end))
         (time (format-time-string "[%Y-%m-%d %a %H:%M]")))
    (with-current-buffer (find-file-noselect vv/syllabus-current-file)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert
       (format "* %s\n:PROPERTIES:\n:Captured: %s\n:END:\n\n#+begin_example\n%s\n#+end_example\n\n"
               heading time text))
      (save-buffer)))
  (message "Captured into %s" vv/syllabus-current-file))

(defun vv/syllabus-new-file-and-append (beg end)
  "Create a new syllabus file, set it current, then append region."
  (interactive "r")
  (when (vv/syllabus--blocked-buffer-p)
    (user-error "Syllabus capture is disabled for files under ~/proj/"))
  (vv/syllabus-new-file t)
  (vv/syllabus-append-region beg end))

(defun vv/insert-time-seconds ()
  "Insert the current local time with seconds."
  (interactive)
  (insert (format-time-string "%H:%M:%S")))

(defun dotspacemacs/user-config ()
  "Configuration for user code:
This function is called at the very end of Spacemacs startup, after layer
configuration.
Put your configuration code here, except for variables that should be set
before packages are loaded."
  (require 'editorconfig) ;; dependency

  ;; GUI Emacs.app starts with a PID-suffixed daemon sockname, so
  ;; `server-name' defaults to e.g. "server7592" and `emacsclient'
  ;; (which looks for "server") fails. Force the canonical name;
  ;; `dotspacemacs-enable-server' starts the server after this runs.
  (require 'server)
  (setq server-name "server")

  (gptel-make-gh-copilot "Copilot")

  ;; Terminal clipboard via OSC 52. In a TTY frame (SSH/mosh + tmux +
  ;; Ghostty), Emacs cannot reach the host Mac clipboard through X11 or
  ;; pbcopy. Pipe killed text to ~/bin/osc52-yank, which writes the OSC 52
  ;; escape to a tty visible to Ghostty (see also dot_tmux.conf.tmpl).
  ;; Synchronous: async start-process lost short writes here.
  (defun my/osc52-yank-to-host (text)
    (when (executable-find "osc52-yank")
      (with-temp-buffer
        (insert text)
        (call-process-region (point-min) (point-max) "osc52-yank"))))
  (when (and (not (display-graphic-p))
             (not (eq system-type 'darwin)))
    (setq interprogram-cut-function #'my/osc52-yank-to-host))

  ;; macOS PTY buffers are 1024 bytes, so Magit Git subprocesses stall on a
  ;; PTY. Pipes skip that tax. Leave PTYs on Linux so passphrase prompts work.
  ;; totbwf: advise start-process; Magit has its own knob. Skip Tramp remotes.
  ;; https://www.reddit.com/r/emacs/comments/1qlnde7/comment/o1fq5lj/
  ;; https://irreal.org/blog/?p=13567
  (when (eq system-type 'darwin)
    (setq magit-process-connection-type nil)
    (defun vv/darwin-use-pipe (fn &rest args)
      "Run FN with a pipe, not a PTY, when `default-directory' is local."
      (if (file-remote-p default-directory)
          (apply fn args)
        (let ((process-connection-type nil))
          (apply fn args))))
    (advice-add 'start-process :around #'vv/darwin-use-pipe)
    ;; compile uses start-file-process-shell-command, not start-process.
    (advice-add 'compilation-start :around #'vv/darwin-use-pipe)
    ;; With a pipe on stdin and no path argument, rg searches stdin and
    ;; waits forever. counsel-rg passes no path, so SPC / shows nothing.
    ;; An explicit "." makes rg search the directory, as counsel already
    ;; does on Windows. See okf/investigations/counsel-rg-pipe-stdin.md.
    (with-eval-after-load 'counsel
      (unless (member "." counsel-rg-base-command)
        (setq counsel-rg-base-command
              (append counsel-rg-base-command '("."))))))

  ;; lsp-mode sends (inlineCompletion . ()), which JSON-encodes as null.
  ;; tsgo rejects null for that field and never finishes initialize.
  ;; An object matches the LSP spec. See emacs-lsp/lsp-mode#5081 and
  ;; okf/investigations/tsgo-inline-completion-null.md.
  (defun vv/lsp-inline-completion-object (caps)
    "Replace a null inlineCompletion capability with an object."
    (when-let ((td (assoc 'textDocument caps)))
      (when (null (alist-get 'inlineCompletion (cdr td)))
        (setf (alist-get 'inlineCompletion (cdr td))
              '((dynamicRegistration . :json-false)))))
    caps)
  (with-eval-after-load 'lsp-mode
    (advice-add 'lsp--client-capabilities :filter-return
                #'vv/lsp-inline-completion-object))

  (spacemacs/set-leader-keys
    "n s y" #'vv/syllabus-append-region
    "n s Y" #'vv/syllabus-new-file-and-append
    "n s n" #'vv/syllabus-new-file
    "n s f" #'vv/syllabus-set-current-file
    "iT" #'vv/insert-time-seconds)

  ;; ignore tests
  (spacemacs/set-leader-keys-for-major-mode
    'typescript-mode
    "gR" #'my/xref-find-references)

  ;; ---------------
  (with-eval-after-load 'tree-sitter
    (require 'tree-sitter-langs)

    (tree-sitter-hl-add-patterns
        'typescript
      [
       ;; Parameter type annotations: (x: Type)
       (required_parameter type: (type_annotation (_) @sig_type))

       ;; Return type annotations: (): Type
       (function_signature return_type: (type_annotation (_) @sig_type))

       ;; Arrow function return type: (): Type => ...
       (arrow_function return_type: (type_annotation (_) @sig_type))
       ]))

  (with-eval-after-load 'tree-sitter-hl
    (defvar tree-sitter-hl-face-mapping-alist nil)
    (setf (alist-get 'sig_type tree-sitter-hl-face-mapping-alist)
          'my/ts-signature-type-face))

  ;; Built-in treesit (Emacs 29+) is separate from the old
  ;; tree-sitter package above. python-pytest uses built-in
  ;; treesit and needs the Python grammar in
  ;; ~/.emacs.d/tree-sitter/. That path lives in the Spacemacs
  ;; clone, so chezmoi does not track the .dylib. Ensure it
  ;; here so fresh machines self-heal.
  ;; `treesit-language-source-alist' is unbound until treesit loads.
  ;; Install then signals "Cannot find recipe for this language".
  ;; This Emacs accepts grammar ABI 13 only. v0.20.2 is that ABI.
  ;; A newer tag builds ABI 14 or 15 and stays unloadable.
  (when (and (fboundp 'treesit-available-p)
             (treesit-available-p))
    (require 'treesit)
    (add-to-list 'treesit-language-source-alist
                 '(python "https://github.com/tree-sitter/tree-sitter-python" "v0.20.2"))
    (unless (treesit-language-available-p 'python)
      (treesit-install-language-grammar 'python)))

  ;; -----
  ;; TTY frames cannot render :box (GUI-only, pixel based). Use a light
  ;; yellow background instead, so function names/defs stand out in terminal.
  (custom-set-faces
   '(font-lock-type-face ((t (:inherit default))))          ; types
   `(font-lock-function-name-face
     ((t ,(if (display-graphic-p)
              '(:box (:line-width -1) :weight normal)
            '(:background "#fdf6b2" :foreground "#3a3000" :weight bold))))) ; signatures / defs
   '(font-lock-variable-name-face ((t (:inherit default))))
   '(font-lock-string-face ((t (:inherit default))))
   '(font-lock-constant-face ((t (:inherit default))))
   '(font-lock-keyword-face ((t (:inherit default))))
   '(font-lock-comment-face ((t (:inherit shadow)))))

  ;; The github-copilot layer adds this hook before user-config runs.
  ;; Remove it now. After `copilot' loads is too late for the first file.
  (remove-hook 'prog-mode-hook #'copilot-mode)

  ;; Show the first Clojure file without a wait.
  ;; See okf/investigations/emacs-slow-first-file.md
  ;;
  ;; `lsp-mode' loads every client in this list for the first LSP buffer.
  ;; Add a client here when you use a new LSP language.
  (setq lsp-client-packages '(lsp-clojure lsp-eslint lsp-javascript lsp-pyright
                                          lsp-ruff))
  ;; Agent worktrees are copies of the repository. Do not watch them.
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-file-watch-ignored-directories
                 "[/\\\\]\\.claude[/\\\\]worktrees\\'"))
  ;; Each other backend adds a check for a file outside a Git repository.
  (setq vc-handled-backends '(Git))
  ;; CIDER loads when you first use one of its commands, not with `clojure-mode'.
  ;; After you connect to a REPL, `cider-auto-mode' turns on `cider-mode'.
  (remove-hook 'clojure-mode-hook #'cider-mode)
  (defun my/cider-setup-clojure-major-mode (mode-map mode-hook)
    "Bind the CIDER start keys in MODE-MAP without loading CIDER.
Set the session system in MODE-HOOK, as CIDER does."
    (define-key mode-map (kbd "C-c M-x") #'cider)
    (define-key mode-map (kbd "C-c M-j") #'cider-jack-in-clj)
    (define-key mode-map (kbd "C-c M-J") #'cider-jack-in-cljs)
    (define-key mode-map (kbd "C-c M-c") #'cider-connect-clj)
    (define-key mode-map (kbd "C-c M-C") #'cider-connect-cljs)
    (add-hook mode-hook (lambda () (setq-local sesman-system 'CIDER))))
  ;; The CIDER autoloads call these functions when `clojure-mode' loads.
  ;; CIDER replaces each alias with its own function when it loads.
  (pcase-dolist (`(,function . ,light)
                 '((cider--setup-clojure-major-mode
                    . my/cider-setup-clojure-major-mode)
                   (cider--setup-menu-for-clojure-major-mode . ignore)))
    (when (and (fboundp function)
               (autoloadp (symbol-function function)))
      (defalias function light)))
  (with-eval-after-load 'sesman
    (require 'cider))
  ;; The clojure layer binds these functions, but CIDER does not autoload them.
  (dolist (command '(cider-connected-p cider-symbol-at-point
                     cider-eval-buffer cider-eval-defun-at-point
                     cider-eval-defun-to-comment cider-eval-last-sexp
                     cider-eval-last-sexp-and-replace cider-eval-list-at-point
                     cider-eval-ns-form cider-eval-region
                     cider-eval-sexp-at-point cider-eval-sexp-up-to-point
                     cider-find-and-clear-repl-output
                     cider-inspect-last-sexp cider-interrupt cider-javadoc
                     cider-load-buffer cider-pop-back
                     cider-pprint-eval-defun-at-point
                     cider-pprint-eval-defun-to-comment
                     cider-pprint-eval-last-sexp
                     cider-pprint-eval-last-sexp-to-comment
                     cider-quit cider-repl-require-repl-utils
                     cider-repl-switch-to-other cider-restart
                     cider-switch-to-repl-buffer cider-test-show-report
                     cider-undef sesman-goto))
    (unless (fboundp command)
      (autoload command "cider" nil t)))
  ;; Every code file uses these packages. Load one per idle step after startup,
  ;; so that the first file does not wait for them and typing stays responsive.
  (defun my/preload-when-idle (features)
    "Load FEATURES one at a time while Emacs is idle."
    (when features
      (require (car features) nil t)
      (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.05) nil
                           #'my/preload-when-idle (cdr features))))
  (run-with-idle-timer 0.3 nil #'my/preload-when-idle
                       '(yasnippet yasnippet-snippets smartparens-config flycheck
                         company markdown-mode lsp-mode clojure-mode))

  (use-package fontaine
    :ensure t
    :if (or (daemonp) (display-graphic-p))
    :config
    (setq fontaine-presets
          `((regular)
            (medium
             :default-weight semilight)
            (large
             :default-weight semilight
             :default-height 180
             :bold-weight extrabold)
            (t ; our shared fallback properties
             :default-family ,(my/font-family :fixed)
             :default-weight normal
             :default-height ,(* 10 my/gui-mono-font-size)
             :fixed-pitch-family ,(my/font-family :fixed)
             :fixed-pitch-weight normal
             :fixed-pitch-height 1.0
             :variable-pitch-family ,(my/font-family :variable)
             :variable-pitch-weight normal
             :variable-pitch-height ,(/ (float my/gui-font-size) my/gui-mono-font-size)
             ;; No :bold-family or :italic-family here. With a family set,
             ;; every face that inherits `bold' or `italic' renders in the
             ;; proportional font, also in code, shell and minibuffer text.
             ;; Without a family, bold and italic follow the underlying face:
             ;; fixed pitch in code, variable pitch in prose buffers.
             :bold-weight bold
             :italic-slant italic
             :line-spacing 0.2)))
    ;; Spacemacs core sets `fixed-pitch' :family to `unspecified' for all frames.
    ;; The new-frame default then holds `ignore-defface'. Each `disable-theme'
    ;; merges that default into every frame, so a theme switch drops the mono
    ;; family and Org indent, blocks and code fall back to the proportional font.
    (defun my/fontaine-sync-new-frame-fixed-pitch ()
      "Copy the `fixed-pitch' family of the preset into the new-frame default."
      (let ((family (face-attribute 'fixed-pitch :family)))
        (when (stringp family)
          (set-face-attribute 'fixed-pitch t :family family))))
    (add-hook 'fontaine-set-preset-hook #'my/fontaine-sync-new-frame-fixed-pitch)
    (fontaine-set-preset (or (fontaine-restore-latest-preset) 'regular))
    (fontaine-mode 1))

  ;; Leuven paints `default', `fringe', `org-default' and others pure white.
  ;; `load-theme' re-reads the theme file, so the rewrite runs on each enable.
  (defun my/warm-white-backgrounds (spec)
    "Return SPEC with each white :background replaced by `my/paper-background'."
    (cond
     ((atom spec) spec)
     ((and (eq (car spec) :background)
           (stringp (cadr spec))
           (member (downcase (cadr spec)) '("white" "#ffffff")))
      (cons :background
            (cons my/paper-background (my/warm-white-backgrounds (cddr spec)))))
     (t (cons (my/warm-white-backgrounds (car spec))
              (my/warm-white-backgrounds (cdr spec))))))

  (defun my/leuven-paper-background (theme)
    "Give the light Leuven THEME the paper background instead of white."
    (when (eq theme 'leuven)
      (let (faces)
        (dolist (setting (get theme 'theme-settings))
          (when (eq (car setting) 'theme-face)
            (let* ((spec (nth 3 setting))
                   (warm (my/warm-white-backgrounds spec)))
              (unless (equal spec warm)
                (push (list (nth 1 setting) warm) faces)))))
        (when faces
          (let ((custom--inhibit-theme-enable nil))
            (apply #'custom-theme-set-faces theme faces))))))
  (add-hook 'enable-theme-functions #'my/leuven-paper-background)
  (when (custom-theme-enabled-p 'leuven)
    (my/leuven-paper-background 'leuven))

  (use-package fancy-compilation
    :commands (fancy-compilation-mode)
    :init
    ;; Defaults would hide Emacs's prelude and the shell line in every
    ;; `compile' buffer (fancy-compilation--compilation-start deletes buffer).
    (setq fancy-compilation-override-colors nil
          fancy-compilation-quiet-prelude nil)
    (with-eval-after-load 'compile
      (fancy-compilation-mode)))

  ;; Cljbang: Clojure-like language compiled to elisp (https://github.com/borkdude/cljbang.el)
  ;; Browse a GitHub repo as files: C-x C-f /github:owner/repo RET
  (use-package remoto
    :commands (global-remoto-mode remoto-browse)
    :config
    (global-remoto-mode 1))

  (use-package cljbang
    :commands (cljbang-load-file cljbang-require)
    :init
    (spacemacs/declare-prefix "oc" "cljbang")
    (spacemacs/set-leader-keys
      "oc l" #'cljbang-load-file
      "oc r" #'cljbang-require)
    :config
    (require 'cljbang-mode))

  ;; https://github.com/abrochard/mermaid-mode
  ;; Compile with mmdc from `npm install -g @mermaid-js/mermaid-cli`.
  ;; Shim path survives node upgrades; plain "mmdc" also resolves
  ;; via exec-path-from-shell on macOS.
  (use-package mermaid-mode
    :ensure t
    :mode ("\\.mmd\\'" . mermaid-mode)
    :config
    (setq mermaid-mmdc-location "/Users/signalpillar/.local/share/mise/shims/mmdc")
    ;; Vector output stays sharp at any zoom for large diagrams.
    (setq mermaid-output-format ".svg"))

  (use-package spacious-padding
    :if (or (daemonp) (display-graphic-p))
    :demand t
    :config
    (setq spacious-padding-widths
          '(:internal-border-width 14
            :fringe-width 16
            :right-divider-width 1
            :mode-line-width 4))
    (setq window-divider-default-places t
          window-divider-default-right-width 1
          window-divider-default-bottom-width 1)
    (face-spec-set 'window-divider
                   '((((background light)) :foreground "#B0B0B0")
                     (((background dark)) :foreground "#686868")))
    (window-divider-mode 1)
    (spacious-padding-mode 1))

  (defun my/enable-document-variable-pitch ()
    (when (display-graphic-p)
      (variable-pitch-mode 1)))

  ;; Text that inherits the default foreground shares this colour.
  (face-spec-set 'default
                 '((((type graphic mac haiku) (background light))
                    :foreground "#505050")))

  (defconst my/org-fixed-pitch-keywords
    '(("^[ \t]+" 0 'fixed-pitch append)
      ("^[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\)[ \t]+" 0 'fixed-pitch append))
    "Font-lock rules that draw Org list structure in the fixed-pitch family.")

  (defun my/org-fixed-pitch-structure ()
    "Draw leading spaces and list markers of this Org buffer in fixed pitch.
`org-indent-mode' sizes its virtual indent and its wrapped-line prefix in
fixed-pitch columns. Real leading spaces and `- ' markers are buffer text.
`variable-pitch-mode' draws them in the proportional font, which is narrower.
Nested lists then collapse and wrapped lines miss their first-line text."
    (when (display-graphic-p)
      (font-lock-add-keywords nil my/org-fixed-pitch-keywords 'append)))

  (defconst my/markdown-mono-scale
    (if (eq my/default-font-pair 'monaco-lato)
        (/ (float my/gui-mono-font-size) my/gui-font-size)
      0.80)
    "Scale editable GUI Markdown tables and code relative to prose.")

  (defun my/markdown-fixed-pitch-code ()
    "Keep table columns and fenced code aligned in GUI Markdown buffers."
    (when (display-graphic-p)
      (let ((style (list :family (face-attribute 'fixed-pitch :family nil 'default)
                         :height my/markdown-mono-scale)))
        (face-remap-add-relative 'markdown-table-face style)
        (face-remap-add-relative 'markdown-inline-code-face style)
        ;; Match only backticks that Markdown already marked as delimiters.
        (font-lock-add-keywords
         nil `(("`+" (0 (let ((faces (ensure-list (get-text-property (match-beginning 0) 'face))))
                          (when (and (memq 'markdown-markup-face faces)
                                     (not (memq 'markdown-code-face faces))
                                     (not (memq 'markdown-table-face faces)))
                            ',style)) prepend))) 'append)
        (face-remap-add-relative 'markdown-pre-face :family (plist-get style :family))
        ;; Native syntax faces can override the family and size of markdown-code-face.
        ;; Prepend only those attributes so token colours and weights survive.
        (font-lock-add-keywords
         nil
         (mapcar (lambda (matcher) `(,matcher (0 ',style prepend)))
                 '(markdown-match-gfm-open-code-blocks
                   markdown-match-gfm-code-blocks
                   markdown-match-gfm-close-code-blocks
                   markdown-match-fenced-start-code-block
                   markdown-match-fenced-code-blocks
                   markdown-match-fenced-end-code-block))
         'append))))

  (defun my/markdown-defer-jit-lock-on-tables ()
    "Defer jit-lock in buffers with large GFM tables.
TTY scroll fontifies each new window. Table rows with many
backticks make `markdown-match-code' expensive."
    (when (> (how-many "^|" (point-min) (point-max)) 40)
      (setq-local jit-lock-defer-time 0.05)))

  ;; Skip font-lock while scroll keys are pending. Markdown tables
  ;; otherwise hitch on every newly visible line.
  (setq redisplay-skip-fontification-on-input t
        fast-but-imprecise-scrolling t)

  (add-hook 'org-mode-hook #'my/enable-document-variable-pitch)
  (add-hook 'org-mode-hook #'my/org-fixed-pitch-structure)
  (add-hook 'org-mode-hook (lambda () (org-superstar-mode 1)))
  (add-hook 'markdown-mode-hook #'my/enable-document-variable-pitch)
  (add-hook 'markdown-mode-hook #'my/markdown-fixed-pitch-code)
  (add-hook 'markdown-mode-hook #'my/markdown-defer-jit-lock-on-tables)

  (custom-set-faces
   '(org-link ((t (:underline nil :weight normal :slant normal :background nil))))
   '(org-block ((t (:inherit fixed-pitch))))
   '(org-block-begin-line ((t (:inherit fixed-pitch))))
   '(org-block-end-line ((t (:inherit fixed-pitch))))
   '(org-code ((t (:inherit fixed-pitch))))
   ;; org-indent inherits org-hide only. variable-pitch-mode then draws
   ;; those spaces in the proportional font, and the virtual indent collapses.
   '(org-indent ((t (:inherit (org-hide fixed-pitch)))))
   ;; org-hide draws the hidden leading stars of a heading. They are buffer
   ;; text, so they need the same mono width as the virtual indent.
   '(org-hide ((t (:inherit fixed-pitch))))
   ;; org-superstar sets these faces on list markers. They inherit default,
   ;; so they win over the fixed-pitch rule and draw the marker in Inter.
   '(org-superstar-item ((t (:inherit fixed-pitch))))
   '(org-superstar-ordered-item ((t (:inherit fixed-pitch))))
   '(org-table ((t (:inherit fixed-pitch))))
   '(org-verbatim ((t (:inherit fixed-pitch))))
   '(markdown-code-face ((t (:inherit fixed-pitch))))
   '(markdown-inline-code-face ((t (:inherit fixed-pitch)))))
  (setq org-activate-links '(bracket angle radio tag date footnote))

  ;; mermaid-mode defines org-babel-execute:mermaid but ships no
  ;; ob-mermaid.el, which org-babel-do-load-languages below would
  ;; require and fail on. Load the mode eagerly and satisfy the
  ;; feature so startup succeeds.
  (require 'mermaid-mode)
  (unless (featurep 'ob-mermaid)
    (provide 'ob-mermaid))

  (org-babel-do-load-languages
   'org-babel-load-languages
   '(
     (awk . t)
     (dot . t)
     (emacs-lisp . t)
     (restclient . t)
     (graphql . t)
     (gnuplot . t)
     (makefile . t)
     (ocaml . t)
     (js . t)
     (mermaid . t)
     (org . t)
     (perl . t)
     (python . t)
     (shell . t)
     (sql . t)
     (sqlite . t)))

  ;; Bind F7 to start the profiler
  (global-set-key (kbd "<f7>") 'profiler-start)

  ;; Bind F8 to stop the profiler and show the report
  (global-set-key (kbd "<f8>") (lambda () (interactive) (profiler-stop) (profiler-report)))

  ;; setup jest (test tool)
  (dolist (major-mode '(typescript-mode js2-mode typescript-tsx-mode))
    (spacemacs/set-leader-keys-for-major-mode major-mode
      "tp" 'jest-test-run-all-tests
      "ta" 'jest-test-rerun-test
      "tn" 'jest-test-run
      "tt" 'jest-test-run-at-point)
    (spacemacs/declare-prefix-for-mode major-mode "mt" "test"))

  ;; Spacemacs reads this file (`~/.spacemacs.d/init.el`), not `~/.spacemacs'.
  ;; Use stock `compilation-mode' instead of `jest-test-compilation-mode'
  ;; (no jest-test ansi-color `compilation-filter-hook' on that buffer).
  (with-eval-after-load 'jest-test-mode
    (defun jest-test-run-command (command)
      "Run compilation COMMAND in NPM project root."
      (jest-test-update-last-test command)
      (let ((comint-scroll-to-bottom-on-input t)
            (comint-scroll-to-bottom-on-output t)
            (comint-process-echoes t)
            (compilation-buffer-name-function 'jest-test-compilation-buffer-name))
        (compile command 'compilation-mode)))

    (add-hook 'compilation-mode-hook
              (lambda ()
                (when (equal (buffer-name)
                             jest-test-compilation-buffer-name-base)
                  (setq-local compilation-error-regexp-alist
                              jest-test-compilation-error-regexp-alist)))))

  (spacemacs/set-leader-keys "cC" 'sp/compile-line-or-prompt)

  ;; `SPC p l' creates the project layout and then runs the counsel
  ;; file/buffer picker, so a new layout always starts by visiting a file and
  ;; paying its LSP / tree-sitter load. Start on dired at the project root
  ;; instead. Magit and the picker stay available at the ivy prompt.
  (defun vv//persp-switch-project-with-action (project switch-action)
    "Open PROJECT's layout and run SWITCH-ACTION in it.
SWITCH-ACTION is any `projectile-switch-project-action' value."
    (spacemacs||switch-project-persp project
      (let ((projectile-switch-project-action switch-action))
        (counsel-projectile-switch-project-by-name project))))

  (defun spacemacs//ivy-persp-switch-project-action (project)
    "Default action for `spacemacs/ivy-persp-switch-project'.
Open PROJECT's layout on dired at the project root."
    (vv//persp-switch-project-with-action project 'projectile-dired))

  (defun vv/ivy-persp-switch-project-to-vc (project)
    "Open PROJECT's layout on magit status, or `vc-dir' outside git."
    (vv//persp-switch-project-with-action project 'projectile-vc))

  (defun vv/ivy-persp-switch-project-to-file (project)
    "Open PROJECT's layout on the counsel file and buffer picker."
    (vv//persp-switch-project-with-action
     project (lambda () (counsel-projectile ivy-current-prefix-arg))))

  ;; Alternative landing buffers at the `SPC p l' prompt: `M-o v' for magit,
  ;; `M-o f' for the file and buffer picker.
  (with-eval-after-load 'ivy
    (ivy-add-actions
     'spacemacs/ivy-persp-switch-project
     '(("v" vv/ivy-persp-switch-project-to-vc "magit status or vc-dir")
       ("f" vv/ivy-persp-switch-project-to-file "find file or buffer"))))

  (setq auto-mode-alist
        (append '(("\\.graphql\\'" . fundamental-mode))
                auto-mode-alist))

  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize))

  ;; Speed up package loading and loads package only when needed
  (setq package-quickstart t)
  (setq use-package-always-defer t)

  ;; Disable backup files and modeline while loading.
  (setq
   mode-line-format nil
   make-backup-files nil
   backup-directory-alist '((".*" . "~/.local/share/Trash/files")))

  )


;; Do not write anything past this comment. This is where Emacs will
;; auto-generate custom variable definitions.
(defun dotspacemacs/emacs-custom-settings ()
  "Emacs custom settings.
This is an auto-generated function, do not modify its content directly, use
Emacs customize menu instead.
This function is called at the very end of Spacemacs initialization."
  (custom-set-variables
   ;; custom-set-variables was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(blink-cursor-mode nil)
   '(column-number-mode t)
   '(jest-test-command-string
     " yarn run jest --coverage=false %s %s --testPathPattern %s")
   '(package-selected-packages
     '(ace-link ace-window acme-theme aggressive-indent all-the-icons auto-compile
                auto-highlight-symbol auto-yasnippet avy-jump-helm-line
                centered-cursor-mode clean-aindent-mode code-review
                column-enforce-mode company company-web compleseus-spacemacs-help
                consult consult-lsp consult-yasnippet cucumber-goto-step
                gherkin-mode define-word devdocs diminish
                dired-quick-sort direnv disable-mouse dotenv-mode drag-stuff
                dumb-jump eat elisp-def elisp-demos elisp-slime-nav ellama embark
                embark-consult emmet-mode emr esh-help eshell-prompt-extras
                eshell-z eval-sexp-fu evil-anzu evil-args evil-cleverparens
                evil-collection evil-easymotion evil-escape evil-evilified-state
                evil-exchange evil-goggles evil-iedit-state evil-indent-plus
                evil-lion evil-lisp-state evil-matchit evil-mc evil-nerd-commenter
                evil-numbers evil-org evil-surround evil-textobj-line evil-tutor
                evil-unimpaired evil-visual-mark-mode evil-visualstar
                expand-region eyebrowse fancy-battery flycheck-elsa
                flycheck-package flycheck-pos-tip git-link git-messenger git-modes
                git-timemachine gitignore-templates gnuplot golden-ratio
                google-translate gptel graphql-mode haml-mode helm-ag
                helm-c-yasnippet helm-comint helm-company helm-css-scss
                helm-descbinds helm-git-grep helm-ls-git helm-lsp helm-make
                helm-mode-manager helm-org helm-org-rifle helm-projectile
                helm-purpose helm-swoop helm-themes helm-xref hide-comnt
                highlight-indentation highlight-numbers highlight-parentheses
                hl-todo holy-mode htmlize hungry-delete hybrid-mode impatient-mode
                indent-guide info+ inspector jest-test-mode js-doc js2-refactor
                json-mode json-navigator json-reformat json-snatcher launchctl
                link-hint livid-mode lorem-ipsum lsp-origami lsp-ui macrostep
                marginalia multi-line multi-term multi-vterm nameless nano-theme
                neotree nodejs-repl nofrils-acme-theme npm-mode ob-graphql
                ob-restclient open-junk-file orderless org-cliplink org-contrib
                org-download org-mime org-pomodoro org-present org-projectile
                org-rich-yank org-superstar orgit-forge osx-clipboard
                osx-dictionary osx-trash overseer ox-twbs page-break-lines paradox
                password-generator pbcopy pcre2el persp-mode popwin posframe
                prettier-js pug-mode quickrun rainbow-delimiters request
                restart-emacs restclient reveal-in-osx-finder sass-mode scss-mode
                selectrum shell-pop slim-mode smeargle space-doc spaceline
                spacemacs-purpose-popwin spacemacs-whitespace-cleanup
                string-edit-at-point string-inflection symbol-overlay symon
                tagedit term-cursor terminal-here toc-org toml-mode tree-sitter
                tree-sitter-langs tsc typescript-mode undo-fu undo-fu-session
                vertico vi-tilde-fringe volatile-highlights vs-light-theme vterm
                vundo web-beautify web-completion-data web-mode wgrep winum
                writeroom-mode ws-butler yaml-mode yasnippet-snippets))
   '(safe-local-variable-values
     '((eval let*
             ((root (locate-dominating-file default-directory ".dir-locals.el"))
              (file
               (and root (expand-file-name "emacs/work-journal-agent.el" root))))
             (when (and file (file-exists-p file)) (load file nil t)))
       (typescript-backend . tide) (typescript-backend . lsp)
       (javascript-backend . tide) (javascript-backend . tern)
       (javascript-backend . lsp))))
  (custom-set-faces
   ;; custom-set-faces was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(font-lock-comment-face ((t (:inherit shadow))))
   '(font-lock-constant-face ((t (:inherit default))))
   `(font-lock-function-name-face
     ((t ,(if (display-graphic-p)
              '(:box (:line-width -1) :weight normal)
            '(:background "#fdf6b2" :foreground "#3a3000" :weight bold)))))
   '(font-lock-keyword-face ((t (:inherit default))))
   '(font-lock-string-face ((t (:inherit default))))
   '(font-lock-type-face ((t (:inherit default))))
   '(font-lock-variable-name-face ((t (:inherit default))))
   '(org-link ((t (:underline nil :weight normal :slant normal :background nil)))))
  )

(defun sp/compile-line-or-prompt ()
  "If the current line (and subsequent lines ending with '\\') is non-empty, use it as the default for `compile`.
Otherwise, behave as the plain `compile` command."
  (interactive)
  (let ((line "")
        (continue t))
    (save-excursion
      ;; Read lines until a line without a trailing backslash is found
      (while continue
        (let ((current-line (string-trim
                             (buffer-substring-no-properties
                              (line-beginning-position)
                              (line-end-position)))))
          (if (string-empty-p current-line)
              (setq continue nil)  ;; Stop on empty line
            (setq line (concat line current-line "\n"))
            (forward-line 1)
            (setq continue (string-suffix-p "\\" current-line))))))
    ;; Remove the final newline if one exists
    (setq line (string-trim-right line))
    (if (not (string-empty-p line))
        (let ((compile-command line))
          (call-interactively 'compile))
      (call-interactively 'compile))))

(defun sp/workflows/mark-git-branch-as-done (main-branch)
  ;; depends on magit
  (interactive (list (read-string "Main branch: " "main")))

  (let ((branch-to-delete (magit-get-current-branch)))
    (magit-branch-checkout main-branch)
    (call-interactively 'magit-branch-delete branch-to-delete)
    (call-interactively 'magit-pull))
  )
