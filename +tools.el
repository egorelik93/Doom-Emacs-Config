;;; +tools.el -*- lexical-binding: t; -*-

(after! lsp-mode
  ; lsp-ui-doc has issues for me on wslg.
  ; Using eldoc-box instead; see below for that config
  (setq lsp-ui-doc-enable nil)

  (setq lsp-ui-doc-include-signature t)

  (setq lsp-ui-doc-show-with-mouse nil)
  (setq lsp-ui-doc-use-childframe t)
  (setq lsp-ui-doc-use-webkit nil)

  (setq lsp-ui-doc-alignment 'window)

  (setq lsp-ui-doc-position 'at-point)
  (setq lsp-ui-doc-border (face-foreground 'default))

  (setq lsp-eldoc-enable-hover t)
  (setq lsp-signature-auto-activate t)
  (setq lsp-signature-render-documentation t)
  (setq lsp-eldoc-render-all t)

  (setq lsp-headerline-breadcrumb-enable t)
  (setq lsp-ui-sideline-enable t)
  (setq lsp-ui-sideline-show-code-actions t)
  (setq lsp-ui-sideline-enable t)
  (setq lsp-ui-sideline-show-hover nil)
  (setq lsp-modeline-code-actions-enable t)
  (setq lsp-ui-sideline-enable t)
  (setq lsp-ui-sideline-show-diagnostics t)
  (setq lsp-modeline-diagnostics-enable t)
  (setq lsp-completion-show-detail t)
  (setq lsp-completion-show-kind t)

  ; If I were going to keep this menu onscreen always, this is what I would set the width to.
  ; But, I'd rather have a code map I sometimes can call up.
  ; Not sure if lsp-ui-imenu is the best means for that.
  ; (setq lsp-ui-imenu-window-width 25)

  ; Supposedly slow, but sometimes useful. No indicator though.
  (setq lsp-enable-folding nil)

  ;(map! "<f12>" #'lsp-ui-doc-glance)
  (map! "<f12>" #'eldoc-box-help-at-point)
  (map! "S-<f12>" #'lsp-describe-thing-at-point)

  (setq lsp-inlay-hint-enable t)
  (setq lsp-lens-enable t)
  (custom-set-faces!
    '(lsp-inlay-hint-face :foreground "dim gray" :height 0.9 :slant italic))

  (setq lsp-idle-delay 0.6)

  (setq lsp-response-timeout 30)
  (setq lsp-enable-file-watchers nil)

  (setq lsp-log-io nil)

  ; Doubt we still need this
  (setq lsp-debounce-full-sync-notifications-interval 2.0)


  (defvar my-lsp-startup-time nil)

  (add-hook! 'lsp-before-initialize-hook (setq my-lsp-startup-time (current-time)))

  (advice-add 'lsp--error :around
              (lambda (orig-fn msg &rest args)
                (unless (and my-lsp-startup-time
                             (<= (float-time (time-subtract (current-time) my-lsp-startup-time)) 5))

                  (apply orig-fn msg args))))

  ; In this function and its peers, the core message is actually the first element of args,
  ; but in lsp--message it becomes the second element.
  ; Note that info, warn, and error have green, yellow, and red faces respectively.
  (advice-add 'lsp--warn :around
              (lambda (orig-fn format-string &rest args)
                (unless (and (>= (length args) 1)
                              (let ((s (seq-elt args 0)))
                                (and s (stringp s)
                                     (string-match-p "content modified" s))))
                  (apply orig-fn format-string args))))

  (defun lsp-booster--advice-json-parse (old-fn &rest args)
    "Try to parse bytecode instead of json."
    (or
     (when (equal (following-char) ?#)
       (let ((bytecode (read (current-buffer))))
         (when (byte-code-function-p bytecode)
           (funcall bytecode))))
     (apply old-fn args)))
  (advice-add (if (progn (require 'json)
                         (fboundp 'json-parse-buffer))
                  'json-parse-buffer
                'json-read)
              :around
              #'lsp-booster--advice-json-parse)

  (defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
    "Prepend emacs-lsp-booster command to lsp CMD."
    (let ((orig-result (funcall old-fn cmd test?)))
      (if (and (not test?)                             ;; for check lsp-server-present?
               (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
               lsp-use-plists
               (not (functionp 'json-rpc-connection))  ;; native json-rpc
               (executable-find "emacs-lsp-booster"))
          (progn
            (when-let ((command-from-exec-path (executable-find (car orig-result))))  ;; resolve command from exec-path (in case not found in $PATH)
              (setcar orig-result command-from-exec-path))
            (message "Using emacs-lsp-booster for %s!" orig-result)
            (cons "emacs-lsp-booster" orig-result))
        orig-result)))
  (advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command)
  )

(after! eglot
  (map! "<f12>" #'eldoc-box-help-at-point))

(use-package! eldoc-box
  :after (:any lsp-mode eglot)
  :config
  (global-eldoc-mode +1)

  ;; Eldoc displays in echo area/minibuffer by default
  ;; This gives you the quick, non-intrusive help
  (setq eldoc-echo-area-use-multiline-p 1)  ; Allow multiple lines in echo
  (setq eldoc-echo-area-prefer-doc-buffer nil)  ; Keep it in echo area

  (setq eldoc-documentation-strategy #'eldoc-documentation-compose)

  (setq eldoc-box-clear-with-C-g t)
  (setq eldoc-box-only-multi-line t)

  (custom-set-faces!
    `(eldoc-box-border :background ,(face-foreground 'default)))
)

; Disables rebase mode, if desired.
;(use-package! magit
;  :defer t
;  :init
;  (setq auto-mode-alist (rassq-delete-all 'git-rebase-mode auto-mode-alist))
;  :config
;  (setq auto-mode-alist (rassq-delete-all 'git-rebase-mode auto-mode-alist)))

(unless (modulep! :tools magit)
  ;; From doom's magit module
  (use-package! git-commit
    :hook (doom-first-file . global-git-commit-mode)
    :config
    (set-yas-minor-mode! 'git-commit-mode)

    ;; Enforce git commit conventions.
    ;; See https://chris.beams.io/posts/git-commit/
    (setq git-commit-summary-max-length 50
          git-commit-style-convention-checks '(overlong-summary-line non-empty-second-line))
    (setq-hook! 'git-commit-mode-hook fill-column 72)
    ))
;; Either way, doom enabling global-git-commit-mode in doom-first-file
;; means it misses the first file.
(add-hook 'global-git-commit-mode-hook #'git-commit-setup-check-buffer)

; Having issues with it hanging.
(set-file-template! 'gitignore-mode :ignore t)

(after! magit
  ;; Doom turns off `magit-revision-insert-related-refs' because it is expensive,
  ;; but I like to at least always see the parents.
  ;; So what we will do is turn it back on, but only display parents by defaults
  ;; Use my/magit-show-related-refs to get all the information.
  (setq magit-revision-insert-related-refs t
        magit-revision-insert-related-refs-display-alist '((parents . t)
                                                           (merged . nil)
                                                           (contained . nil)
                                                           (follows . nil)
                                                           (precedes . nil)))

  (defun my/magit-show-related-refs ()
    "When visiting a commit, shows all parents"
    (interactive)
    (let ((magit-revision-insert-related-refs 'all)
          (magit-revision-insert-related-refs-display-alist nil))
      (magit-refresh)))

  (map! :localleader :map magit-revision-mode-map
        :desc "Show related refs" "r" #'my/magit-show-related-refs)


  ;; Determined by Claude.
  (dolist (mode '(magit-status-mode magit-diff-mode magit-revision-mode))
    (put mode 'magit-diff-default-arguments
         (cons "--color-moved=plain"
               (get mode 'magit-diff-default-arguments))))
  )


(defun my-suppress-popup (pred)
  (push `(,pred display-buffer-no-window (allow-no-window . t))
        +popup--display-buffer-alist)
  )

(defun add-to-display-buffer-alist (entry)
  (push entry +popup--display-buffer-alist))

(defun my-rust-dap-program ()
  (concat (projectile-project-root) "target/debug/" (projectile-project-name))
  )

(after! dap-mode
  (dap-mode 1)
  (require 'dap-codelldb)
  (require 'dap-lldb)
  (require 'dap-gdb)

  (setq dap-auto-configure-features '(sessions locals breakpoints))

  ; For some reason, the codelldp I downloaded for dape almost always has issues with dap,
  ; with the panes not showing up and always the 'process filter' 'malformed message' error.
  ;(setq dap-codelldb-debug-program "~/.doom.d/debug-adapters/codelldb/extension/adapter/codelldb")
  (setq dap-codelldb-debug-path "~/.doom-emacs.d/.local/etc/dap-extension/vscode/codelldb")
  (dap-codelldb-setup)

  (setq dap-lldb-debug-program '("/usr/sbin/lldb-dap"))

  (dap-register-debug-template "Rust::LLDB::Run"
                               (list :type "lldb"
                                     :request "launch"
                                     :name "Rust::Run"
                                     :console "integratedTerminal" ; "internalConsole"; "externalTerminal"
                                     :program (my-rust-dap-program)
                                     :cwd (projectile-project-root)
                                     :stopOnEntry nil
                                     :args nil))

  (dap-register-debug-template "Rust::LLDB-DAP::Run"
                               (list :type "lldb-vscode"
                                     :request "launch"
                                     :name "Rust::LLDB-DAP::Run"
                                     ;:console "integratedTerminal" ; "internalConsole"; "externalTerminal"
                                     :program (my-rust-dap-program)
                                     :cwd (projectile-project-root)
                                     ;:stopOnEntry nil
                                     :initCommands '("command script import ~/.rustup/toolchains/stable-x86_64-unknown-linux-gnu/lib/rustlib/etc/lldb_lookup.py"
                                                     "command source ~/.rustup/toolchains/stable-x86_64-unknown-linux-gnu/lib/rustlib/etc/lldb_commands")))

  (dap-register-debug-template "Rust::GDB::Run"
                             (list :type "gdb"
                                   :request "launch"
                                   :name "Rust::GDB::Run"
                                   :dap-server-path '("rust-gdb" "-i" "dap")
                                   :gdbpath "gdb"
                                   :target (my-rust-dap-program)
                                   :cwd (projectile-project-root)))

  (map! :map '+dap-running-session-mode-map
        "<f8>" #'dap-next
        "<f9>" #'dap-step-in
        "<f6>" #'dap-step-out
        "<f5>" #'dap-continue)

  (setq dap-ui-buffer-configurations
        `(("*dap-ui-locals*" (side . right) (slot . 1) (window-width . 0.2))
          ("*dap-ui-expressions*" (side . right) (slot . 2) (window-width . 0.2))
          ("*dap-ui-sessions*" (side . right) (slot . 3) (window-width . 0.2))
          ("*dap-ui-breakpoints*" (side . right) (slot . 4) (window-width . 0.2))
          (,dap-ui--debug-window-buffer (side . bottom) (slot . 5) (window-height . 0.2) )
          ("*dap-ui-repl*" (side . bottom) (slot . 1) (window-height . 0.2)))
        )


  (setq dap-external-terminal '("wt.exe" "--title" "dap-mode"
                                "wsl" "-e" "sh" "-c" "{command}"))

  (setq dap-internal-terminal #'dap-internal-terminal-vterm)

  (my-suppress-popup "\\* Rust::Run log\\*\\'")
  (set-popup-rule! "\\*Rust::Run - Rust::Run\\*\\'"
    :height 0.2
    :actions '(display-buffer-below-selected))
)

(defvar my-dape-active-mode-map (make-sparse-keymap) "My custom keymap while debugging")

(after! dape
  (add-to-list 'minor-mode-map-alist (cons 'dape-active-mode my-dape-active-mode-map))

  (map! :map 'my-dape-active-mode-map
        "<f8>" #'dape-next
        "<f9>" #'dape-step-in
        "<f6>" #'dape-step-out
        "<f5>" #'dape-continue)

  (defun my-dape-add-to-config (existing-config new-prop new-value)
    (let* ((cell (assoc existing-config dape-configs))
           (new (copy-sequence (cdr cell)))
           (new (plist-put new new-prop new-value)))
      (setf (alist-get existing-config dape-configs) new)))

  (defun my-dape-new-config (base-config new-name)
      (let* ((cell (assoc base-config dape-configs))
             (new (cl-copy-seq (cdr cell))))
        (setf (alist-get new-name dape-configs) new)))

  ; Replacing Rust's built in pretty printing with an alternate version.
  (my-dape-add-to-config 'codelldb-rust 'command-args
                         '("--port" :autoport))
  (my-dape-add-to-config 'codelldb-rust :initCommands ["command script import ~/downloads/rust-prettifier-for-lldb/rust_prettifier_for_lldb.py"])

  ;; Save breakpoints on quit
  (add-hook 'kill-emacs-hook #'dape-breakpoint-save)
  ;; Load breakpoints on startup
  (dape-breakpoint-load)
  )


(use-package! claude-code-ide
  :defer t
  ;:bind ("C-c C-'" . claude-code-ide-menu) ; Set your favorite keybinding
  :init
  (map! :leader "M-'" #'claude-code-ide-menu
                "o l c" #'claude-code-ide-menu)

  :config
  (claude-code-ide-emacs-tools-setup) ; Optionally enable Emacs MCP tools

  ;; Be careful to not use left arrow to get to old sessions;
  ;; while this seemingly worked with vterm, this is actually the agent picker,
  ;; and it turns the current session into a background agent
  ;; (thus forcing fullscreen render and breaking scrolling in ghostel).
  (setq claude-code-ide-terminal-backend 'ghostel)

  (setq claude-code-ide-window-width 40)

  ; Unfortunately, Windows steals C-<escape>
  (advice-add #'claude-code-ide--configure-vterm-buffer :after (lambda ()
                (local-set-key (kbd "<escape>") #'claude-code-ide-send-escape)))

  ;; Created by Claude.
  (when (featurep :system 'windows)
    ;; On native Windows, `shell-file-name-quote-list' is nil, so
    ;; `split-string-shell-command' ignores the backslash escapes that
    ;; `shell-quote-argument' produces for Bash.
    (defvar shell-file-name-quote-list)
    (defadvice! +claude-code-ide-parse-command-a (fn command)
      :around #'claude-code-ide--parse-command-string
      (require 'shell)
      (let ((shell-file-name-quote-list (or shell-file-name-quote-list '(?\s))))
        (funcall fn command))))
  )
