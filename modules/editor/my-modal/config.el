;;; modules/editor/my-modal/config.el -*- lexical-binding: t; -*-

; Compenstates for cursor functionality assumed in this file
(unless (modulep! :editor evil)
  ; Copied from evil-core.el

  (defun evil-set-cursor-color (color)
    "Set the cursor color to COLOR."
    (unless (equal (frame-parameter nil 'cursor-color) color)
      ;; `set-cursor-color' forces a redisplay, so only
      ;; call it when the color actually changes
      (set-cursor-color color)))

  ; Copied from doom evil module

  ;; We want to update the colors after a new theme has been enabled, but this
  ;; is tricky: whenever a cursor color is applied, Emacs will automatically
  ;; change the 'cursor face accordingly to keep it in sync. As a result, we
  ;; read and store the new theme colors as early as possible, and in particular
  ;; before evil performs its next cursor refresh.
  (add-hook! '(doom-load-theme-hook doom-after-modules-config-hook) :depth -100
    (defun +evil-update-cursor-color-h ()
      ;; Use a flashy color for emacs state.
      (put 'cursor 'evil-emacs-color  (face-foreground 'warning))
      (put 'cursor 'evil-normal-color (face-background 'cursor))))
  (defun +evil-default-cursor-fn ()
    (evil-set-cursor-color (get 'cursor 'evil-normal-color)))
  (defun +evil-emacs-cursor-fn ()
    (evil-set-cursor-color (get 'cursor 'evil-emacs-color)))

  (defun evil-set-cursor (specs)
  "Change the cursor's apperance according to SPECS.
SPECS may be a cursor type as per `cursor-type', a color
string as passed to `set-cursor-color', a zero-argument
function for changing the cursor, or a list of the above.

If SPECS is nil, this function does not have an effect;
pass (list nil) instead to indicate a nil `cursor-type'
\(i.e., to disable the cursor)."
  (unless (and (not (functionp specs))
               (listp specs)
               (null (cdr-safe (last specs))))
    (setq specs (list specs)))
  (dolist (spec specs)
    (cond
     ((functionp spec)
      (ignore-errors (funcall spec)))
     ((stringp spec)
      (evil-set-cursor-color spec))
     (t
      (setq cursor-type spec)))))

  (setq evil-state 'emacs)
  (defun evil-emacs-state-p () t)
  )


(defun update-evil-emacs-cursor ()
  (evil-set-cursor #'my-evil-emacs-cursor-fn)
  )

; Based on conditions in evil-esc from evil-core.el, but adds my own.
(setq my-esc-pred (lambda () (and
                         ;; We gain access to boon-quit in terminals
                         ;; but in exchange lose access to keyboard-escape-quit.
                         ;; We make up for this by adding some of the lost
                         ;; functionality to boon-quit.
                         ;;(not (bound-and-true-p boon-command-state))
                         (or (not (boundp 'evil-local-mode)) evil-local-mode (evil-ex-p)
                             (active-minibuffer-window))
                         (not (bound-and-true-p god-local-mode))
                         )))

(defun boon-exit-insert-state-unless-god ()
  (interactive)
  (if (bound-and-true-p god-local-mode) (god-local-mode 0) #'boon-quit))

; Boon is cool, but still needs a lot of configuration to work with anything else.
(use-package! boon
  :config
  (require 'boon-qwerty)

  ; We need to run our redirected bindings after boon-qwerty has been loaded.
  (provide 'my-redirect-evil-to-boon)

  ; powerline is an older modeline package, distinct from doom modeline.
  ; No point in running both.
  ;(require 'boon-powerline)
  ;(boon-powerline-theme)


  (defun my-special-mode-class-p ()
    (and (eq (get major-mode 'mode-class) 'special)
         (not (boon-shell-mode-p))
         (not (string-prefix-p "doom" (symbol-name major-mode)))
         (not (eq major-mode 'messages-buffer-mode)))
    )

  ;; Copied and extended from boon, which doesn't include ghostel
  (defun boon-shell-mode-p ()
    "Is the `major-mode' any of the shell modes?"
    (derived-mode-p 'comint-mode 'eshell-mode 'term-mode 'vterm-mode 'ghostel-mode))

  ; The normal implementation applies to any special mode, which includes lots of modes
  ; without custom keybindings.
  (defun boon-special-mode-p ()
  "Should the mode use `boon-special-state'? Less aggressive than original."
  (or ;(and (eq (get major-mode 'mode-class) 'special)
      ;     (not (boon-shell-mode-p))
      ;     (not (string-prefix-p "doom" (symbol-name major-mode))))
      (my-special-mode-class-p)
      (-some 'eval boon-special-conditions)
      ;(memq major-mode boon-special-mode-list)
      (derived-mode-p boon-special-mode-list)))

  (setq boon-insert-conditions '((and (not (string= (buffer-name (current-buffer)) "BOON-TUTORIAL"))
                                      (not (and (eq (get major-mode 'mode-class) 'special)
                                                (not (boon-shell-mode-p)))))))

  (after! evil
    ; Removing this in favor of boon usage.
    (defvar evil-backup-motion-state-modes evil-motion-state-modes)
    (setq evil-motion-state-modes nil)

    (defvar evil-backup-normal-state-modes evil-normal-state-modes)
    (setq evil-normal-state-modes nil)

    (advice-add 'evil-set-initial-state :around
                (lambda (orig-fn mode state)
                  (if (and state (eq state 'normal))
                      (add-to-list 'evil-backup-normal-state-modes mode)
                    (funcall orig-fn mode state))))

    (setq boon-insert-conditions `((or ,(car boon-insert-conditions)
                                       (derived-mode-p evil-backup-normal-state-modes))))

    (after! evil-collection
      (setq evil-normal-state-modes nil)

      (evil-set-initial-state 'messages-buffer-mode 'insert)

      ; This suppresses *Messages* from starting in evil normal mode.
      ; However, the default boon behavior is to put this in special mode,
      ; which has no keybindings.
      (with-current-buffer "*Messages*"
        (evil-change-to-initial-state)
        )
      )
    )

  (remove-hook 'minibuffer-setup-hook 'boon-minibuf-hook)

  (advice-add #'boon-update-cursor :around
              (lambda (_)
                "Do not rely on boon's update cursor"
                (when (and (eq (current-buffer) (window-buffer (selected-window)))
                           (eq evil-state 'emacs))
                  (update-evil-emacs-cursor))))

  ; Savehist gets extremely large if we allow boon to store changes in shells.
  (advice-add 'boon/after-change-hook :before-until
            (lambda (&rest _) (boon-shell-mode-p)))

  ;; Inspired by https://github.com/yantar92/emacs-config/blob/master/config.org#boon-navigation--search
  ;; but a more restricted implementation.
  (defvar my-push-message-nomsg nil)
  (defadvice! my-push-mark (args)
    :filter-args #'push-mark
    (if my-push-message-nomsg
        (list (car args) t (caddr args))
      args))

  ; Override boon's behavior to not care if it's read-only.
  (defun boon-set-insert-state ()
    "Switch to insert state."
    (interactive)
    (let ((my-push-message-nomsg t))
      (boon-set-state 'boon-insert-state)))

  ; Boon does not save the state normally, which I find annoying.
  (remove-hook 'window-selection-change-functions 'boon-reset-state-for-switchw)


  ; Created by Claude.
  ; Doom's `doom/escape' layers (snippets, popups, indicator refresh, etc.) are
  ; designed around evil's state changes. `boon-quit' ends in a direct
  ; `keyboard-quit' call, which bypasses the remap to `doom/escape'. Let boon's
  ; own layers go first, then `doom-escape-hook', then the real `keyboard-quit',
  ; the same order Doom uses with evil. Deliberately not ported from
  ; `doom/escape': the macro guard (Esc should still be able to end a macro),
  ; the `this-command' bookkeeping, and `inhibit-quit' (so C-g can still
  ; interrupt a hung hook).
  ; The replacement is a named function with the original passed via a dynamic
  ; variable, not a closure: this file is loaded as source, where closures are
  ; much more expensive to create.
  ; Like stock `ESC ESC ESC', the third consecutive press exits a recursive
  ; edit. Presses consumed by boon's own layers still count.

  (defvar my-boon-quit--orig nil)
  (defvar my-boon-quit--count 0)

  (defun my-boon-quit--keyboard-quit ()
    (interactive)
    (or (run-hook-with-args-until-success 'doom-escape-hook)
        (if (and (> (recursion-depth) 0) (>= my-boon-quit--count 3))
            (exit-recursive-edit)
          (funcall my-boon-quit--orig))))

  (defadvice! my-boon-quit-doom-escape-a (fn &rest args)
    :around #'boon-quit
    (setq my-boon-quit--count
          (if (eq last-command 'boon-quit) (1+ my-boon-quit--count) 1))
    (let ((my-boon-quit--orig (symbol-function 'keyboard-quit)))
      (letf! ((#'keyboard-quit #'my-boon-quit--keyboard-quit))
        (apply fn args))))


  (boon-mode)
  (boon-insert)

  (defvar boon-map-property-alist
    '((command . boon-map)
      (insert . boon-insert-map)
      (special . boon-special-map)))
  (defvar boon-map-alist
    `((command . ,boon-command-map)
      (insert . ,boon-insert-map)
      (special . ,boon-special-map)))

  (defun make-boon-map (mode state &optional merge-with)
    (let* ((map (if (listp merge-with) (make-composed-keymap merge-with) (make-sparse-keymap)))
          (boon-map-property (cdr (assq state boon-map-property-alist)))
          (boon-map (if-let ((existing (get mode boon-map-property)))
                        existing
                     (cdr (assq state boon-map-alist)))))
      (set-keymap-parent map boon-map)
      (put mode boon-map-property map)
    ))

  (map! :map 'boon-moves-map
        "j" #'backward-char
        "l" #'forward-char
        "i" #'previous-line
        "k" #'next-line
        "u" #'boon-smarter-backward
        "o" #'boon-smarter-forward
        "h" #'boon-beginning-of-line
        ";" #'boon-end-of-line
        "m" #'avy-goto-word-1
        "p" nil
        "J" #'backward-paragraph
        "L" #'forward-paragraph
        "I" #'boon-smarter-upward
        "K" #'boon-smarter-downward
        "M" #'avy-goto-char
        "H" nil
        "O" nil)

  ; While these are clearly motions, boon itself places the scroll functions on the command map.
  ; Most likely this has something to do with the motion map being special for selectors.
  (map! :map 'boon-command-map
        "C-j" #'scroll-down-line
        "C-l" #'scroll-up-line
        "<C-i>" #'pixel-scroll-interpolate-up ; C-i is always equivalent to terminal TAB.
                                              ; Thus, picking a frequent command that already has
                                              ; a less reachable key, namely Page Up.
        ;; In some terminals, C-j is always equivalent to C-RET.
        ;; Since C-i is useless anyway, may as well rebind use for C-k to replace C-j.
        "C-k" '(menu-item "" pixel-scroll-interpolate-down
                :filter (lambda (cmd) (if (my-graphic-keyboard-p)
                                     #'pixel-scroll-interpolate-down
                                   #'scroll-down-line)))
        "C-S-j" (lookup-key global-map (kbd "C-j"))
        ;; Fallbacks in case you do want scrolling in terminals
        "C-p" #'pixel-scroll-interpolate-up
        "C-n" #'pixel-scroll-interpolate-down

        ;; Normally prefer smarter-forward/backward,
        ;; and really should be mixing with plain forward/backward-char,
        ;; but for long lines this is convenient.
        ;; Extremely tentative - pressing Ctrl, then my Code layer modifier,
        ;; then j or l, ends up doing the same thing.
        ;; So feel free to override this if a better idea comes up.
        "U" #'left-word
        "O" #'right-word

        ;; Moved from C-M-l.
        ;; Seems possibly useful, so do keep an eye if this
        ;; gets confusing.
        "C-M-p" #'reposition-window

        "C-M-j" #'evil-scroll-column-left
        "C-M-l" #'evil-scroll-column-right
        "C-M-i" #'my-scroll-left-screen
        "C-M-k" #'my-scroll-right-screen
        )

  (when (boundp '+dashboard-mode-map)
    (defvar +dashboard-mode-boon-map (make-boon-map '+dashboard-mode 'command +dashboard-mode-map))
    (defvar +dashboard-mode-boon-special-map (make-boon-map '+dashboard-mode 'special +dashboard-mode-map))

    (map! :map (+dashboard-mode-boon-map +dashboard-mode-boon-special-map)
          "i" #'+dashboard/backward-button
          "k" #'+dashboard/forward-button))


  (defvar my-boon-enable-esc-chord nil
    "Causes the sequence fj (or whatever we choose) typed quickly to exit insert state.
Suggested to enable this on machines where we cannot remap keys.
Note it does not work in boon-special-state; it would break local bindings.")
  (when my-boon-enable-esc-chord
    ;; Found this snippet at https://github.com/jyp/boon/issues/140
    (setq boon-two-char-escape-sequence "fj")
    (setq boon-two-char-escape-delay 0.06)

    (defun boon--two-char-exit-insert-state (s)
      (when boon-insert-state
        (let ((modified (buffer-modified-p)))
          (insert (elt s 0))
          (let* ((second-char (elt s 1))
                 (event
                  (if defining-kbd-macro
                      (read-event nil nil)
                    (read-event nil nil boon-two-char-escape-delay))))
            (when event
              (if (and (characterp event) (= event second-char))
                  (progn
                    (backward-delete-char 1)
                    (set-buffer-modified-p modified)
                    (boon-set-command-state))
                (push event unread-command-events)))))))

    (defun boon-two-char-exit-insert-state ()
      (interactive)
      (boon--two-char-exit-insert-state boon-two-char-escape-sequence))

    (define-key boon-insert-map (substring boon-two-char-escape-sequence 0 1)
                #'boon-two-char-exit-insert-state))

  (defvar my-boon-esc-as-escape nil
    "Make C-[ behave exactly as escape in insert-like states, even where they
are distinguishable.
An alternative solution on machines with limited remap possibilities -
though at least Caps Lock <-> Ctrl is suggested for this one.")
  (when my-boon-esc-as-escape
    (map! (:map boon-insert-map "<C-[>" #'boon-set-command-state)
          (:map boon-special-map "<C-[>" #'boon-set-command-state)))


  ; I am not using evil mode much; more convenient for C-z to be boon when I only
  ; have a laptop keyboard.
  ; Can use <leader> z to access visual modes directly.
  (after! evil
    ; It is too late to set evil-toggle-key.
    ; For whatever reason, this fails if we try to set that too.
    (evil-set-toggle-key "C-M-z")

    ; To keep a consistent state, don't allow switching evil states from boon.
    (map! :map boon-command-map "C-M-z" #'ignore)
    )

  (map! (:after evil :nvomr "C-z" #'evil-emacs-state)
        (:map boon-insert-map
         :ei "C-z" #'boon-set-command-state)
        (:map boon-special-map
         :ei "C-z" #'boon-set-command-state)
        (:map boon-command-map
         "C-z" #'boon-set-insert-like-state))

  ; Redefine quit bindings to not overwrite evil

  (when (modulep! :editor evil)
    (map! :map boon-command-map boon-quit-key nil)
    (map! :map boon-command-map :ei boon-quit-key #'boon-quit)

    (map! :map boon-special-map boon-quit-key nil)
    (map! :map boon-special-map :ei boon-quit-key #'boon-set-command-state)

    (map! :map boon-insert-map boon-quit-key nil)
    (map! :map boon-insert-map :ei boon-quit-key #'boon-set-command-state)

    (map! :map global-map boon-quit-key nil)
    (map! :map global-map :ei boon-quit-key #'keyboard-quit)

    (map! :map minibuffer-local-map boon-quit-key nil)
    (map! :map minibuffer-local-map :ei boon-quit-key #'keyboard-quit)

    (map! :map minibuffer-local-ns-map boon-quit-key nil)
    (map! :map minibuffer-local-ns-map :ei boon-quit-key #'keyboard-quit)

    (map! :map minibuffer-local-completion-map boon-quit-key nil)
    (map! :map minibuffer-local-completion-map :ei boon-quit-key #'keyboard-quit)

    (map! :map minibuffer-local-must-match-map boon-quit-key nil)
    (map! :map minibuffer-local-must-match-map :ei boon-quit-key 'keyboard-quit)

    (map! :map isearch-mode-map boon-quit-key nil)
    (map! :map isearch-mode-map :ei boon-quit-key 'isearch-abort))
  )

(use-package! theist-mode
  :defer t
  :init
  (after! boon

    ;; Created by Claude.
    (defun my/theist-boon-flip (key)
      "Return what to type for KEY, following Boon's Control flip."
      (let* ((ev (aref key 0))
             (mods (and (integerp ev) (event-modifiers ev))))
        (cond
         ((or (not (integerp ev)) (memq 'meta mods)
              (memq ev (append "\t\r\e{}[]$&=<>:;/?.,'`\"" nil)))
          key)
         ((memq 'control mods)
          (vector (event-convert-list
                   (append (remq 'control mods) (list (event-basic-type ev))))))
         (t (vector (event-convert-list (list 'control ev)))))))

    (defun my/boon-theist-menu (prefix-keys)
      "Theist menu item with Boon's flip."
      `(menu-item ,(format "theist-%s" (key-description prefix-keys)) ,prefix-keys
        :filter (lambda (&optional _)
                  ;; Created by Claude
                  (let ((theist-transformations '(my/theist-boon-flip))
                        (quit (make-sparse-keymap)))
                    (define-key quit (kbd "C-g") #'keyboard-quit)
                    (define-key quit (kbd "C-h") #'which-key-C-h-dispatch)
                    (make-composed-keymap
                     (list quit (theist-full-remap ,prefix-keys)))))))

    (defvar my-boon-c-leader nil
      "Prioritizes access to doom leader on boon c.

On machines with alt-tap, it doesn't make much sense to do this.
But on machines on where that is not available, it is a
reasonable alternative.")

    ;; Boon's c doesn't work which-key, so let's replace with theist.
    ;; Though there are other differences.
    (if my-boon-c-leader
        (map! :map boon-command-map "c" (theist-menu (kbd "C-c")))
      (map! :map boon-command-map "c" (my/boon-theist-menu (kbd "C-c"))))

    ;; Another fallback for my C-S-c.
    (map! :map boon-command-map "C" (theist-menu (kbd "C-S-c"))))

  ;; A variation has been moved into the main config.el.
  ;;:config
  ;;(map! :leader :desc "C-c" "M-c" #'theist-C-c)
  )

;(map! :map '+dashboard-mode-map "i" #'+dashboard/backward-button)
;(map! :map '+dashboard-mode-map "k" #'+dashboard/forward-button)

; Copied and modified from module

(defvar +god-read-only-mode-color "Gray"
  "Cursor and bar color when `read-only-mode' is enabled.")

(defvar +god-overwrite-mode-color "Yellow"
  "Cursor and bar color when `overwrite-mode' is enabled.")

(defvar +god-fill-overflow-color "IndianRed"
  "Cursor and bar color when fill column width has been exceeded.")

(defun +god--toggle-on-overwrite-h ()
  (if (bound-and-true-p overwrite-mode)
      (god-local-mode-pause)
    (god-local-mode-resume)))

(defun +god--configure-modeline-h ()
  "Configure doom-modeline bar color depending on mode."
  (let* ((is-fill-overflow (> (current-column) fill-column))
         (previous-cursor-color (frame-parameter nil 'cursor-color))
         (previous-modeline-color (and (facep 'doom-modeline-bar)
                                       (face-background 'doom-modeline-bar)))
         (is-god-mode (bound-and-true-p god-local-mode))
         (next-modeline-color
          (cond (buffer-read-only +god-read-only-mode-color)
                (is-fill-overflow +god-fill-overflow-color)
                (overwrite-mode +god-overwrite-mode-color)
                ((and is-god-mode (or previous-cursor-color (face-background 'cursor))))
                (t 'unspecified))
          ))
    (when (and (facep 'doom-modeline-bar)
               (fboundp 'doom-modeline-refresh-bars)
               (not (eq previous-modeline-color next-modeline-color)))
      (set-face-attribute 'doom-modeline-bar nil :background next-modeline-color)
      (doom-modeline-refresh-bars))))

(use-package! god-mode
  :defer
  :config

  (add-hook! 'god-mode-enabled-hook #'+god--configure-modeline-h)
  (add-hook! 'god-mode-disabled-hook #'+god--configure-modeline-h)

  (add-hook! 'overwrite-mode-hook #'+god--toggle-on-overwrite-h)

  (after! evil
    (add-hook! 'god-mode-enabled-hook #'update-evil-emacs-cursor)
    (add-hook! 'god-mode-disabled-hook #'update-evil-emacs-cursor))

  ; Not really what god mode is meant for, but I like this.
  ; Easier than trying to learn evil mode just to use hjkl.
  (map! :map god-local-mode-map
        (:after evil
         "j" #'evil-next-line
         "k" #'evil-previous-line
         "h" #'evil-backward-char
         "l" #'evil-forward-char)
         ; Normally would be used to switch evil states, which we don't want from here.
         ; Instead, let's use it to get back the lost kill-line.
         "z" #'kill-line
        )

  (after! which-key
    (which-key-enable-god-mode-support)))

(defun +set-cursor-color (color)
  (unless (eq color (frame-parameter nil 'cursor-color))
    (set-cursor-color color)))

(defun my-evil-emacs-cursor-fn ()
  "Configure cursor type and color and doom-modeline bar color depending on mode."
  (let* ((is-fill-overflow (> (current-column) fill-column))
         (is-god-mode (bound-and-true-p god-local-mode))
         (next-cursor-type
          (cond (buffer-read-only 'box)
                ((and overwrite-mode is-god-mode) 'hollow)
                ((bound-and-true-p boon-command-state) boon-command-cursor-type)
                ((bound-and-true-p boon-special-state) boon-special-cursor-type)
                ((or is-god-mode overwrite-mode) 'box)
                (t 'bar))))
    (unless (eq cursor-type next-cursor-type)
      (setq cursor-type next-cursor-type))
    (cond (buffer-read-only (evil-set-cursor-color +god-read-only-mode-color))
          (is-fill-overflow (evil-set-cursor-color +god-fill-overflow-color))
          ((and is-god-mode overwrite-mode) (evil-set-cursor-color +god-overwrite-mode-color))
          (is-god-mode (+evil-default-cursor-fn))
          ((bound-and-true-p boon-special-state) (evil-set-cursor-color boon-special-cursor-color))
          ((bound-and-true-p boon-command-state) (+evil-default-cursor-fn))
          (t (+evil-emacs-cursor-fn)))
    ))


(after! evil
  (setq evil-disable-insert-state-bindings t)
  (setq evil-default-state 'emacs)

  ; This is not recommended compared to disable-insert-state-bindings,
  ; but as an emacs user first, I prefer not to have insert state.
  (defalias 'evil-insert-state 'evil-emacs-state)

  (map! :nm "C-e" #'doom/forward-to-last-non-comment-or-eol)
  (map! :nm "C-m" #'evil-scroll-line-down)

  (setq evil-combined-normal-state-map (make-composed-keymap evil-normal-state-map evil-motion-state-map))
  (map! :e "M-o" #'evil-execute-in-normal-state)
  (map! :leader :desc "vim" "z" evil-combined-normal-state-map)

  (setq evil-lbrace-map (lookup-key evil-combined-normal-state-map (kbd "[")))
  (setq evil-rbrace-map (lookup-key evil-combined-normal-state-map (kbd "[")))

  (map! :leader :desc "[" "[" evil-lbrace-map)
  (map! :leader :desc "]" "]" evil-rbrace-map)

  ; Matches modern editors.
  (setq evil-emacs-state-cursor #'my-evil-emacs-cursor-fn)
  (setq evil-motion-state-cursor evil-normal-state-cursor)
  )

(add-hook! 'overwrite-mode-hook
  (when (eq evil-state 'emacs)
    (+god--configure-modeline-h)
    (evil-set-cursor #'update-evil-emacs-cursor)
    ))
