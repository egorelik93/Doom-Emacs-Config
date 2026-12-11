;;; +term.el -*- lexical-binding: t; -*-

(map! :leader :prefix "o"
      (:when (modulep! :term ghostel)
        :desc "Toggle ghostel popup" "t" #'+ghostel/toggle
        :desc "Open ghostel here"    "T" #'+ghostel/here)
      )

;; Created by Claude.
(defun my/ghostel-local ()
  "Open a new ghostel terminal in the local home directory."
  (interactive)
  (my/ghostel-in-directory "~/"))

;; Created by Claude.
(defun my/ghostel-in-directory (dir)
  "Open a new ghostel terminal in DIR, which may be local or remote.
Interactively, prompt starting from the local home directory."
  (interactive (list (read-directory-name "Terminal in: " "~/")))
  (require 'ghostel)
  (let ((default-directory (file-name-as-directory (expand-file-name dir))))
    (ghostel-create nil '(display-buffer-same-window))))

(after! ghostel
  (require 'my-ghostel-stty-workaround)

  ;; Ported from vterm module
  (map! :map ghostel-semi-char-mode-map
        "C-q"   #'ghostel-send-next-key)


  (defvar ghostel-boon-insert-map (make-boon-map 'ghostel-mode 'insert))
  (map! :map ghostel-boon-insert-map
        "<escape>" nil
        "C-z" nil)

  (map! :map ghostel-mode-map
        "<prior>" (lambda () (interactive) (ghostel-send-key "p" "ctrl"))
        "<next>" (lambda () (interactive) (ghostel-send-key "n" "ctrl"))
        ctl-tap-wsl #'ghostel-emacs-mode
        ctl-tap #'ghostel-emacs-mode
        ctl-dbl-tap-wsl #'ghostel-copy-mode
        ctl-dbl-tap #'ghostel-copy-mode)
  (map! :map ghostel-readonly-mode-map
        ctl-tap-wsl #'ghostel-semi-char-mode
        ctl-tap #'ghostel-semi-char-mode
        ctl-dbl-tap-wsl #'boon-set-command-state
        ctl-dbl-tap #'boon-set-command-state
        "<escape>" #'ghostel-semi-char-mode
        "C-z" #'boon-set-command-state
        )

  ; <next> and <prev> are normally set by pixel-scroll-precision-mode and the associated map,
  ; which as a a minor mode has higher priority.
  ; We use this map instead, piggy-backing on a mechanism ghostel uses for mouse scrolling.
  (map! :map ghostel--scroll-intercept-map
        ; Goes up and down in history
        "<prior>" (lambda () (interactive)  (if (eq ghostel--input-mode 'semi-char)
                                           (ghostel-send-key "p" "ctrl")
                                         (ghostel--redispatch-scroll-event 'prior)))
        "<next>" (lambda () (interactive) (if (eq ghostel--input-mode 'semi-char)
                                         (ghostel-send-key "n" "ctrl")
                                       (ghostel--redispatch-scroll-event 'next)))
        )

  (add-to-list 'ghostel-tramp-shells '("sshx" login-shell))
  (add-to-list 'ghostel-tramp-shells '("rpc" login-shell))
  ;; Created by Claude, in association with the tramp sshwsl and wsl methods above.
  ;; The wsl Tramp method has no real tty on the WSL side, so a bare shell is
  ;; non-interactive (no prompt).  `script' allocates a pty inside WSL.
  ;; Known limits: window size isn't forwarded (stty size is 0 0) and Ghostel
  ;; can't inject shell integration, since it doesn't see zsh.
  (add-to-list 'ghostel-tramp-shells
               '("wsl" "/usr/bin/script" nil "-qfec" "zsh -l -i" "/dev/null"))
  (add-to-list 'ghostel-tramp-shells
               '("sshwsl" "/usr/bin/script" nil "-qfec" "zsh -l -i" "/dev/null"))
  )

(after! vterm
  (setq vterm-min-window-width 40)

  (defvar vterm-boon-insert-map (make-boon-map 'vterm-mode 'insert))
  (map! :map vterm-boon-insert-map
        "<escape>" nil
        "C-z" nil)

  (map! :map vterm-mode-map
        ctl-tap-wsl #'vterm-copy-mode
        ctl-tap #'vterm-copy-mode
        ctl-dbl-tap-wsl (lambda () (interactive) (vterm-copy-mode) (boon-set-command-state))
        ctl-dbl-tap (lambda () (interactive) (vterm-copy-mode) (boon-set-command-state))
        )
  (map! :map vterm-copy-mode-map
        ctl-tap-wsl #'vterm-copy-mode
        ctl-tap #'vterm-copy-mode
        ctl-dbl-tap-wsl #'boon-set-command-state
        ctl-dbl-tap #'boon-set-command-state
        )

  (add-to-list 'vterm-tramp-shells '("sshx" login-shell))
  (add-to-list 'vterm-tramp-shells '("rpc" login-shell))
  )
