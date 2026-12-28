;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


; Put exit modifications first, to make sure they still run even with an error in this file.

(defvar my-prompt-on-exit t)
(defvar my-popup-on-exit nil)

(defun my-quit-p (&optional prompt)
  "Do not prompt the user for confirmation when killing Emacs.

Returns t if it is safe to kill this session. Does not prompt if no real buffers
are open."
  (interactive "P")
  (or (not (ignore-errors (doom-real-buffer-list)))
      (if my-prompt-on-exit
          (yes-or-no-p (format "%s" (or prompt "Really quit Emacs?")))
          (if (or use-dialog-box my-popup-on-exit)
              (x-popup-dialog
               t `("Really quit Emacs?"
                   ("Yes" . t)
                   ("Cancel" . nil)))
            t))
      (ignore (message "Aborted"))))

(defun my-quit-fn (&rest _)
  (interactive)
  (my-quit-p
   (format "%s  %s"
           (propertize (nth (random (length +doom-quit-messages))
                            +doom-quit-messages)
                       'face '(italic default))
           "Really quit Emacs?")))

(when (boundp '+doom-quit-messages)
  (setq confirm-kill-emacs #'my-quit-fn))

(when (eq confirm-kill-emacs #'my-quit-fn)
  (advice-add 'handle-delete-frame :around
            (lambda (orig-fn event &rest args)
              (setq my-prompt-on-exit nil)
              (unwind-protect
                  (apply orig-fn event args)
                (setq my-prompt-on-exit t)
                (when (server-running-p)
                  (server-edit)
                  )
                )
              )))

(defun my-noask-quit-message (&rest _)
  (interactive)
  (message (format "%s"
           (propertize (nth (random (length +doom-quit-messages))
                            +doom-quit-messages)
                       'face '(italic default))))
  t)

(when (and (boundp '+doom-quit-messages) (not confirm-kill-emacs))
  (add-hook! kill-emacs-query-functions #'my-noask-quit-message))

;; Suggested by Google.
;; org-persist-write-all can hang on exit when multiple emacs
;; instances are open on Windows, since Windows locks files.
;; This solution only calls org-persist-write-all if any org buffers
;; are open, along with some other protections to avoid hanging.
(when (featurep :system 'windows)
  (defadvice! +org-persist-safe-write-a (fn &rest args)
    :around #'org-persist-write-all
    (when (cl-some (lambda (buf)
                     (with-current-buffer buf
                       (derived-mode-p 'org-mode)))
                   (buffer-list))
      (let ((lock (expand-file-name "org-persist.lock" temporary-file-directory)))
        (if (file-exists-p lock)
            (message "Another Emacs instance is writing org-persist; skipping.")
          (unwind-protect
              (progn
                (write-region "" nil lock nil 'silent)
                (with-timeout (2 (message "org-persist-write-all timed out; skipping."))
                  (apply fn args)))
            (ignore-errors (delete-file lock))))))))


;; Apparently emacs was designed to lock if multiple terminal
;; frames on one daemon are in simultaneous use, assuming
;; multiple users. For a single user it doesn't make sense.
;; This is a new option, so keep an eye out to see if doom eventually
;; sets it.
(setq multiple-terminals-merge-keyboards t)


; Doom apparently sets the default scratch to Fundamental for faster loading,
; compared to the emacs default of lisp.
; Setting this to t causes doom's own scratch to inherit
; whatever was the mode of the previous buffer - but only the first time that scratch is created.
; Since Doom also persists scratch and its mode, as far as I can tell
; this is pretty much only useful for a project-specific scratch starting in that project's mode.
; See this link: https://github.com/doomemacs/doomemacs/issues/490
; For my purposes, running elisp like in the original *scratch* buffer is probably the most useful.
(setq doom-scratch-initial-major-mode 'lisp-interaction-mode)


(add-load-path! "user-lisp")
(when (file-exists-p! ".user-lisp-autoloads.el" (concat doom-user-dir "user-lisp"))
  ;; In theory, this is after $EMACSDIR/user-lisp/.user-lisp-autoloads.el
  ;; would have been required, which this would otherwise disrupt.
  (load! ".user-lisp-autoloads.el" (concat doom-user-dir "user-lisp"))
  )


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
;(setq user-full-name "John Doe"
;      user-mail-address "john@doe.com")
(when (file-exists-p "~/.doom.d/private.el")
  (load-file "~/.doom.d/private.el"))

;; Doom exposes five (optional) variables for controlling fonts in Doom. Here
;; are the three important ones:
;;
;; + `doom-font'
;; + `doom-variable-pitch-font'
;; + `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;;
;; They all accept either a font-spec, font string ("Input Mono-12"), or xlfd
;; font string. You generally only need these two:
;; (setq doom-font (font-spec :family "monospace" :size 12 :weight 'semi-light)
;;       doom-variable-pitch-font (font-spec :family "sans" :size 13))
(setq doom-font (font-spec :family "Cascadia Code" :size 16 :weight 'regular)
      doom-variable-pitch-font (font-spec :family "Calibri" :size 16 :weight 'regular))

(when (file-exists-p "~/.doom.d/local-font-config.el")
  (load-file "~/.doom.d/local-font-config.el"))

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
;(setq doom-theme 'doom-one)

;(setq doom-theme 'my-doom-oceanic-next)
;(setq doom-theme 'ef-owl)
;(setq doom-theme 'catppuccin)
;(setq doom-theme 'batppuccin-macchiato)
(setq doom-theme 'my-doom-batppuccin-macchiato)


(load! "+themes")


(after! doom-modeline
  (require 'my-modeline)
  )

(use-package! breadcrumb
  :defer t
  ;; Needs to be after the mode, not the hook,
  ;; for my-tabline to load in time.
  :after-call centaur-tabs-mode
  :config
  (require 'my-tabline)
  )


;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/org/")

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; Here are some additional functions/macros that could help you configure Doom:
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.

(setq doom-leader-alt-key "C-c"
      doom-localleader-alt-key "C-c l")

;; This works for leader but not localleader
;(map! :map 'override "<f13>" #'doom/leader)
;(map! :map 'override "<Tools>" #'doom/leader)

;(map! :map 'override "<Launch6>" #'my-localleader-alias)

(defconst alt-tap-wsl "M-<Tools>")
;;; In WSL, F13 is getting mapped to <Tools>
(defconst alt-tap "M-<f13>")
(defconst alt-tap-term-raw "\e[25;3~")

(defconst o-hold-wsl "<Launch7>")
(defconst o-hold "<f16>")

(defconst alt-dbl-tap-wsl "M-<Launch5>")
(defconst alt-dbl-tap "M-<f14>")
(defconst alt-dbl-tap-term-raw "\e[26;3~")

(defconst ctl-tap-wsl "C-<Launch6>")
(defconst ctl-tap "C-<f15>")
(defconst ctl-tap-term-raw "\e[28;5~")

(defconst ctl-dbl-tap-wsl "C-<Launch9>")
(defconst ctl-dbl-tap "C-<f18>")
(defconst ctl-dbl-tap-term-raw "\e[32;5~")

(defun translate-to-leader (prompt)
  (if (or
       (equal (this-single-command-raw-keys) (vector last-input-event))
       (equal (this-single-command-raw-keys) (vconcat (listify-key-sequence alt-tap-term-raw))))
      (if (not (evil-emacs-state-p))
          (kbd doom-leader-key)
        (kbd doom-leader-alt-key))
    (kbd alt-tap)
    ))

(defun translate-to-localleader (prompt)
  (if (or
       (equal (this-single-command-raw-keys) (vector last-input-event))
       (equal (this-single-command-raw-keys) (vconcat (listify-key-sequence alt-dbl-tap-term-raw))))
      (if (not (evil-emacs-state-p))
          (kbd doom-localleader-key)
        (kbd doom-localleader-alt-key))
    (kbd alt-dbl-tap)
    ))

(defvar my-esc-pred nil)
(defvar my-esc-delay 0.01)
(defvar my-intercept-esc t
  "Whether we should intercept the escape key.
Same behavior as `evil-intercept-esc', except we changed the default
and extended 'always to cover kkp.
We consider kkp to be like GUI, and thus we interpret t as excluding kkp.
This was already the behavior of evil-intercept-esc,
albeit probably not by design.

In the terminal, escape and a meta key sequence both generate the
same event.  In order to distinguish these, [we use]
`input-decode-map'.  It is not necessary to do this in a graphical
Emacs session.  However, if you prefer to use \"C-[\" as escape (which
is identical to the terminal escape key code), this interception must
also happen in graphical Emacs sessions.  Set this variable to
`always', t (only in the terminal) or nil (never intercept).")

; Modified from evil-esc from evil-core.el
(defun my-esc (map)
  "Translate \\e to `escape' if no further event arrives.
This function is used to translate a \\e event either to `escape'
or to the standard ESC prefix translation map. If \\e arrives,
this function waits for `my-esc-delay' seconds for another
event. If no other event arrives, the event is translated to
`escape', otherwise it is translated to the standard ESC prefix
map stored in `input-decode-map'. When `my-esc-pred' is
a function that returns false, the event is
translated to the ESC prefix.

The translation to `escape' happens only if the current command
has indeed been triggered by \\e. In other words, this will only
happen when the keymap is accessed from `read-key-sequence'. In
particular, if it is access from `define-key' the returned
mapping will always be the ESC prefix map."
  (if (and (or (not my-esc-pred) (funcall my-esc-pred))
           (let ((keys (this-single-command-keys)))
             (and (> (length keys) 0)
                  (= (aref keys (1- (length keys))) ?\e)))
           (sit-for my-esc-delay))
      (prog1 [escape]
        (when defining-kbd-macro
          (end-kbd-macro)
          (setq last-kbd-macro (vconcat last-kbd-macro [escape]))
          (start-kbd-macro t t)))
    map))

;; Created by Claude.
;; kkp's setup defines keys in `input-decode-map' and reads the terminal's reply
;; (which begins with ESC) with `read-event'. Both go through the wrapper that
;; `my-esc' installs, so keep `my-esc' from returning `[escape]' for them.
(defadvice! my-kkp-plain-esc-a (fn &rest args)
  :around #'kkp--terminal-setup
  (let ((my-esc-pred #'ignore))
    (apply fn args)))

;; Created by Claude.
;; kkp decodes its keys through handlers at `ESC [ <digit>', which collides with
;; the keymaps needed for the raw sequences above, all of which start with
;; `ESC [ 2' or `ESC [ 3'. Where kkp is active it wins those two slots (so Esc,
;; `CSI 27 u', decodes), and these sequences are handed to it here instead.
;; kkp has no idea what they mean: it reads 25, 26, 28 and 32 as character codes.
(defun my-kkp-active-p ()
  "Non-nil if the kkp package has set up the current terminal.
That is kkp's own notion of active: its key handlers are installed, even if the
terminal reports no protocol enhancements enabled (the value is then 0)."
  (and (fboundp 'kkp--active-p) (kkp--active-p (frame-terminal))))

;; This function is useful for setting keybindings.
;; But be careful when it gets called; daemons do not
;; necessarily have the same answer as their clients.
(defun my-graphic-keyboard-p ()
  "Non-nil if either we are in a graphical display or kkp is active"
  (or (display-graphic-p) (my-kkp-active-p))
  )

; Must place all modifications to the low-level key maps here;
; They are "terminal-local" variables, which means they will be reset
; for any frames in a second terminal window.
(defun my-init-key-translation-maps ()
  ;; Comment by Claude:
  ;; This function re-runs for each new frame. If that happens while a lone ESC
  ;; is pending in `my-esc', defining keys through the ESC wrapper would get
  ;; `[escape]' instead of the prefix map. Disable the translation meanwhile.
  (let ((my-esc-pred #'ignore))
    (map! :map 'key-translation-map alt-tap-wsl #'translate-to-leader)
    (map! :map 'key-translation-map alt-tap #'translate-to-leader)
    ;; Comment by Claude:
    ;; kkp owns `ESC [ 2' and `ESC [ 3' in terminals where it is active (see
    ;; `my-kkp-term-raw-a'), so these four raw sequences are only defined as keymap
    ;; entries where kkp is not active.
    (unless (my-kkp-active-p)
      (map! :map 'input-decode-map alt-tap-term-raw (kbd alt-tap)))

    (map! :map 'key-translation-map o-hold-wsl (kbd (concat "C-c " alt-tap)))
    (map! :map 'key-translation-map o-hold (kbd (concat "C-c " alt-tap)))

    (map! :map 'key-translation-map alt-dbl-tap-wsl #'translate-to-localleader)
    (map! :map 'key-translation-map alt-dbl-tap #'translate-to-localleader)
    (unless (my-kkp-active-p)
      (map! :map 'input-decode-map alt-dbl-tap-term-raw #'translate-to-localleader))

    ; I have a number of old wsl-specific duplicate keybindings
    ; before I added this, and I don't feel like cleaning them up,
    ; but try to rely on this from now on.
    ; Does not work for other key-translations however; we can't have duplicate
    ; translations, so those cannot be used
    ; here.
    ; If their respective translations do not handle this, we'll need to continue specifying both.
    ; Update as needed.
    (map! :map 'key-translation-map
          ctl-tap-wsl ctl-tap
          ctl-dbl-tap-wsl ctl-dbl-tap)
    (unless (my-kkp-active-p)
      (map! :map 'input-decode-map
            ctl-tap-term-raw (kbd ctl-tap)
            ctl-dbl-tap-term-raw (kbd ctl-dbl-tap)))

    ;; This is part of our workaround for AMD Adrenalin hijacking C-S-x;
    ;; we have an AutoHotkey script that bypasses it, but it does leave a stray C-x.
    ;; Use C-S-x for stray, rare commands we want to put somewhere.
    ;; Ideally these are similar in nature to those in C-x.
    (map! :map 'input-decode-map "C-S-x C-x" "C-S-x")

    ;; A (tentative) fallback for reaching C-S-x on terminals.
    (map! :map 'key-translation-map "C-x M-s" "C-S-x")

    ;; Outer guard modified from Claude (and ultimately evil).
    ;; Wrap only once per terminal; a second wrap would capture the wrapper.
    (let ((term (frame-terminal)))
      (cond
       ((and my-intercept-esc
             (eq (terminal-live-p term) t) ; only patch tty
             (not (terminal-parameter term 'my-esc-wrapped)))
        ; Based on evil-init-esc from evil-core.el
        ; My alt-taps don't work without it.
        (let ((esc-map (lookup-key input-decode-map [?\e])))
          (map! :map input-decode-map [?\e]
                `(menu-item "" ,esc-map :filter ,#'my-esc)))
        (set-terminal-parameter term 'my-esc-wrapped t))
       ((and my-intercept-esc (display-graphic-p))
        ;; In GUIs, we have to manually map C-[.
        ;; Since GUIs don't use ESC, this should be safe.
        (map! :map input-decode-map [?\C-\[] [C-\[]))
       ))

    ;; My own innovation - redirect kkp's C-[ to <C-[>,
    ;; so that we can map the latter once and get it everywhere possible.
    ;; For backwards-compatibility, we then map <C-[>
    ;; according to my-intercept-esc.
    ;; In the case of my-intercept-esc 'always, we have to do this.
    ;; Otherwise, kkp maps its C-[ straight to ESC, in a way
    ;; that bypasses our ESC mapping.
    ;; It doesn't make sense to set 'always
    ;; and then have C-[ be [escape] everywhere
    ;; *except* kkp, after all.
    ;; To get this to work, we had to map kkp's code
    ;; for C-[ to [C-\[] in `my-kkp-term-raw-keys',
    ;; which is already configured to do this sort of thing.
    (if (eq my-intercept-esc 'always)
        (map! :map local-function-key-map [C-\[] [escape])
      (map! :map local-function-key-map [C-\[] [?\C-\[]))
  ))
(unless (daemonp) (my-init-key-translation-maps))
(add-hook 'server-after-make-frame-hook #'my-init-key-translation-maps)
(add-hook 'kkp-terminal-setup-complete-hook #'my-init-key-translation-maps)

; Suppress evil's ESC handling in favor of our version.
(setq evil-intercept-esc nil)

;; Created by Claude.

;; Each value is a key vector, or (RAW-SEQUENCE . FUNCTION) when FUNCTION decides by
;; looking at the raw keys; kkp only reports the start of the sequence there.
(defvar my-kkp-term-raw-keys
  (list (cons (substring alt-tap-term-raw 2) (cons alt-tap-term-raw #'translate-to-leader))
        (cons (substring alt-dbl-tap-term-raw 2) (cons alt-dbl-tap-term-raw #'translate-to-localleader))
        (cons (substring ctl-tap-term-raw 2) (kbd ctl-tap))
        (cons (substring ctl-dbl-tap-term-raw 2) (kbd ctl-dbl-tap))
        ;; C-[
        (cons (substring "\e[91;5u" 2) [C-\[])))

(defadvice! my-kkp-term-raw-a (fn terminal-input)
  :around #'kkp--translate-terminal-input
  (let ((hit (assoc (concat terminal-input) my-kkp-term-raw-keys)))
    (cond ((null hit) (funcall fn terminal-input))
          ((consp (cdr hit))
           (let ((raw (vconcat (listify-key-sequence (cadr hit)))))
             (cl-letf (((symbol-function 'this-single-command-raw-keys)
                        (lambda (&rest _) raw)))
               (funcall (cddr hit) nil))))
          (t (cdr hit)))))


;; A list of keys that some emacs modes bind
;; that doom leader may overriding.
;; If following emacs conventions, this should
;; really only be punctuation.
;; Keep an eye on new additions to leader - including my own.
(defconst my/leader-overriden-keys '(";" ":" "~"
                                     "." "," "<"
                                     "`" "'" "*"
                                     "/"
                                     "SPC" "RET" "TAB"
                                     ;; This one is not actually overriden,
                                     ;; but pairs with "<"
                                     ">"
                                     ))
(defconst my/c-c-maps-to-exclude '(persp-mode-map
                                   projectile-mode-map
                                   general-override-mode-map
                                   flycheck-mode-map))

;; Heavily modified from Claude

(defun my--c-c-submap (map)
  (let ((b (and map (lookup-key map (kbd "C-c")))))
    (and (keymapp b) b)))

(defun my/exclude-keys (map exclude)
  (let ((new-map (make-sparse-keymap))
        (any nil))
    (map-keymap
     (lambda (ev def)
       (unless (or (memq ev exclude)
                   (lookup-key new-map (vector ev)))
         (define-key new-map (vector ev) def)
         (setq any t)))
     map)
    (when any new-map)
    ))

(defun my/original-c-c-map (&optional _map local-only-include maps-to-exclude)
  "C-c bindings of active modes, skipping Doom's override map."
  (interactive)
  (let* ((exclusions (mapcar
                      (lambda (s) (and (boundp s) (symbol-value s)))
                      (append maps-to-exclude my/c-c-maps-to-exclude)))
         (minor-mode-maps (seq-remove (lambda (map) (memq map exclusions)) (current-minor-mode-maps)))
         (local-c-c-map (my--c-c-submap (current-local-map)))
         no-l-map)
    (when local-c-c-map
      (setq no-l-map
            (if local-only-include
                (my/keymap-restrict local-c-c-map local-only-include)
              (my/exclude-keys local-c-c-map '(?l)))))
    (make-composed-keymap
     (delq nil
           (append (mapcar #'my--c-c-submap minor-mode-maps)
                   (list no-l-map))))))

(defun my/keymap-nonempty-p (map)
  "Return non-nil if MAP is not empty."
  (and map
       (catch 'found
         (map-keymap (lambda (_ def) (when def (throw 'found t))) map)
         nil)))

(defun my/keymap-restrict (map includes)
  "Limits keymap MAP to the keys in INCLUDES"
  (let ((some (make-sparse-keymap)))
    (dolist (key includes)
      (let ((b (lookup-key map (kbd key))))
        (when b
          (define-key some (kbd key) b)
          )))
    some))

(map! "C-S-c" '(menu-item "" nil :filter my/original-c-c-map))
(when (fboundp 'theist-menu)
  ;; Aside from replacing our previous use of theist-mode,
  ;; this makes for a reasonable fallback for C-S-c where unavailable.
  (map! :leader "M-c" (theist-menu (kbd "C-S-c"))))

(map! "C-c l"
      `(menu-item "" nil :filter
        ,(lambda (_)
           (let* ((all (my/original-c-c-map nil nil '(yas-minor-mode-map
                                                      outline-minor-mode-map)))
                  (all-nonempty (my/keymap-nonempty-p all))
                  ;; Mode bindings for the C-c characters my leader covers.
                  (found (and all-nonempty (my/keymap-restrict all my/leader-overriden-keys))))
             (when all-nonempty
               (let ((m (make-sparse-keymap)))
                 (when (and found (my/keymap-nonempty-p found))
                   ;; This by default includes any keys from my/leader-overriden-keys on localleader.
                   ;; I believe that actual localleader bindings take priority, however, since
                   ;; this is defined on global-map.
                   (set-keymap-parent m found)
                   ;; This was originally on M-<f13>, so
                   ;; consider bringing it back if we empty that slot.
                   ;;
                   ;; Can't seem to get this working with map!
                   (define-key m (kbd "M-c") (cons "C-c extras" found)))
                 (when (fboundp 'theist-full-remap)
                   ;; This is redundant with C-c M-c, so consider if I like this.
                   (define-key m (kbd "M-<f13>")
                               ;; Based on theist-menu and theist-full-remap,
                               ;; but using `all' instead.
                               (cons
                                "C-c local"
                                `(menu-item "+theist-C-S-c"
                                  (kbd "C-S-c")
                                  :filter (lambda (&optional _)
                                            (make-composed-keymap (mapcar
                                                                   (lambda (it) (theist-remap ',all it))
                                                                   theist-transformations)))))))
                 m))))))


;; Set my tab-to-spaces preferences.
(setq-default tab-stop-list '(4 8 12 16 20))
;; Set my preferred spacing when override-soft-tab-mode is on.
(setq-default override-soft-tab-width 4)


;; Not intending to use this, but relocating from C-RET/<return>,
;; which is getting in my way.
(map! "C-S-x SPC" #'cua-rectangle-mark-mode)

(map! :leader
      (:prefix "b"
               "0" #'+workspace/close-window-or-workspace
               "1" #'delete-other-windows
               "2" #'split-window-below
               "3" #'split-window-right
               "4" ctl-x-4-map
               "5" ctl-x-5-map
               (:after 2C-mode
                       "6" 2C-mode-map)
               "8" iso-transl-ctl-x-8-map
               "o" #'other-window
               "d" #'dired)
      ; This was a good idea in theory,
      ; but in practice I am not using it, and it moved the doom scratch buffer
      ; to an inconvenient combination on a normal keyboard.
      ; Doom apparently wants you to use their scratch buffer instead of the built-in *scratch*.
      ; :leader b x is almost the same command but apparently not a toggle?
      ; Besides, this is messing up preferred bindings for C-x commands.
      ;:desc "C-x" "x" ctl-x-map
      ;"M-x" #'doom/open-scratch-buffer
      )

; Because why not.
(map! "C-x M-c M-b u t t e r f l y" #'butterfly)

; An initial attempt at creating shortcuts in rectangle mode.
; Deprecated in favor of speedrect.
;; (let ((map (lookup-key (current-global-map) (kbd "C-x r"))))
;;   (when (keymapp map)
;;     (map-keymap
;;       (lambda (event binding)
;;           (let ((key-description (single-key-description event)))
;;             (map! :map rectangle-mark-mode-map key-description binding))
;;         )
;;       map)))

(use-package repeat
  :custom
  (repeat-mode +1))

(use-package! speedrect
  :config
    (speedrect-mode))


(load! "+modal")


(after! undo-tree
  ; Terminal accomodation, C-? means backspace
  ; Conveniently currenly mapped to emacs undo-redo in the terminal only.
  ; Confusingly, terminal C-M-_ is actually C-M-/
  (map! :unless (display-graphic-p)
        "C-M-_" #'undo-tree-redo)
  )

;; Created by Claude.
;; A file given on the command line (`emacs FILE') is visited before Doom enables
;; `global-undo-tree-mode', and undo-tree only registers its history loader in
;; `find-file-hook' once it is loaded, so that file's saved history is never read
;; (and is overwritten with an empty tree when it is saved or killed).
;; `doom-first-buffer-hook' runs right after startup in that case; load it there.
(defun my-undo-tree-load-startup-history-h ()
  (when (and buffer-file-name
             (bound-and-true-p undo-tree-mode)
             (not (buffer-modified-p))
             (or (null buffer-undo-tree)
                 (null (undo-tree-node-next (undo-tree-root buffer-undo-tree)))))
    (undo-tree-load-history-from-hook)))
(add-hook 'doom-first-buffer-hook #'my-undo-tree-load-startup-history-h 90)

; Generated by Claude Code, except for :leader j
;;; Avy - configured but entirely unbound in +emacs-bindings.el.
;;; Evil users get this through gs+evilem; emacs users get zero bindings.
;;; M-g (goto-map) is the Emacs-idiomatic home for navigation commands.
(map! ;(:after avy
       (:leader "j" #'avy-goto-char-timer)
       ; Unsure about this one - some modes will overide this.
       "M-j" #'avy-goto-char-timer
       (:map goto-map                    ; M-g prefix
        "j"   #'avy-goto-char-timer     ; M-g j — type to narrow (= gs SPC / gs   / in evil)
        "J"   #'avy-goto-char-2         ; M-g J — 2-char jump      (= gs s in evil)
        "l"   #'avy-goto-line           ; M-g l
        "w"   #'avy-goto-word-1         ; M-g w
        "W"   #'avy-goto-symbol-1)      ; M-g W — jump to symbol by first char
       ;)

      ;; Jump to an isearch match with avy (pick one from all highlights)
      (:after isearch
       :map isearch-mode-map
       "M-j" #'avy-isearch))

;(after! avy
  ; Interesting, but due to the below issue can't really use it.
  ;(setq avy-style 'de-bruijn)
  ;(when (eq avy-style 'de-bruijn)
  ;  ; Doom sets this to nil, but that causes issues with de-bruijn
  ;  (setq avy-single-candidate-jump t))
;  )


;; Allow these; they are useful for long lines.
;; However, they really are idiosyncratic, in part because
;; they cannot be undone by moving the cursor.
;; As such, think very carefully before binding any keys to them.
;; Boon makes them available via the x map on "x <" and "x >".
;; Note they move opposite the direction suggested by the name, so we swap
;; the keys.
(put 'scroll-left 'disabled nil)
(put 'scroll-right 'disabled nil)

(map! "C-x <" #'scroll-right
      "C-x >" #'scroll-left)

;; However, my-modal defines a version that is less ideosyncratic.
;; Continue using C-x < or C-x > when we want auto-scrolling to lock.
(when (modulep! :editor my-modal)
  (map! "C-<prior>" #'my-scroll-left
        "C-<next>" #'my-scroll-right)
  )


(use-package! ligature
  :load-path "path-to-ligature-repo"
  :config
  ;; Enable the "www" ligature in every possible major mode
  (ligature-set-ligatures 't '("www"))
  ;; Enable traditional ligature support in eww-mode, if the
  ;; `variable-pitch' face supports it
  (ligature-set-ligatures 'eww-mode '("ff" "fi" "ffi"))
  ;; Enable all Cascadia and Fira Code ligatures in programming modes
  (ligature-set-ligatures 'prog-mode
                        '(;; == === ==== => =| =>>=>=|=>==>> ==< =/=//=// =~
                          ;; =:= =!=
                          ("=" (rx (+ (or ">" "<" "|" "/" "~" ":" "!" "="))))
                          ;; ;; ;;;
                          (";" (rx (+ ";")))
                          ;; && &&&
                          ("&" (rx (+ "&")))
                          ;; !! !!! !. !: !!. != !== !~
                          ("!" (rx (+ (or "=" "!" "\." ":" "~"))))
                          ;; ?? ??? ?:  ?=  ?.
                          ("?" (rx (or ":" "=" "\." (+ "?"))))
                          ;; %% %%%
                          ("%" (rx (+ "%")))
                          ;; |> ||> |||> ||||> |] |} || ||| |-> ||-||
                          ;; |->>-||-<<-| |- |== ||=||
                          ;; |==>>==<<==<=>==//==/=!==:===>
                          ("|" (rx (+ (or ">" "<" "|" "/" ":" "!" "}" "\]"
                                          "-" "=" ))))
                          ;; \\ \\\ \/
                          ("\\" (rx (or "/" (+ "\\"))))
                          ;; ++ +++ ++++ +>
                          ("+" (rx (or ">" (+ "+"))))
                          ;; :: ::: :::: :> :< := :// ::=
                          (":" (rx (or ">" "<" "=" "//" ":=" (+ ":"))))
                          ;; // /// //// /\ /* /> /===:===!=//===>>==>==/
                          ("/" (rx (+ (or ">"  "<" "|" "/" "\\" "\*" ":" "!"
                                          "="))))
                          ;; .. ... .... .= .- .? ..= ..<
                          ("\." (rx (or "=" "-" "\?" "\.=" "\.<" (+ "\."))))
                          ;; -- --- ---- -~ -> ->> -| -|->-->>->--<<-|
                          ("-" (rx (+ (or ">" "<" "|" "~" "-"))))
                          ;; *> */ *)  ** *** ****
                          ("*" (rx (or ">" "/" ")" (+ "*"))))
                          ;; www wwww
                          ("w" (rx (+ "w")))
                          ;; <> <!-- <|> <: <~ <~> <~~ <+ <* <$ </  <+> <*>
                          ;; <$> </> <|  <||  <||| <|||| <- <-| <-<<-|-> <->>
                          ;; <<-> <= <=> <<==<<==>=|=>==/==//=!==:=>
                          ;; << <<< <<<<
                          ("<" (rx (+ (or "\+" "\*" "\$" "<" ">" ":" "~"  "!"
                                          "-"  "/" "|" "="))))
                          ;; >: >- >>- >--|-> >>-|-> >= >== >>== >=|=:=>>
                          ;; >> >>> >>>>
                          (">" (rx (+ (or ">" "<" "|" "/" ":" "=" "-"))))
                          ;; #: #= #! #( #? #[ #{ #_ #_( ## ### #####
                          ("#" (rx (or ":" "=" "!" "(" "\?" "\[" "{" "_(" "_"
                                       (+ "#"))))
                          ;; ~~ ~~~ ~=  ~-  ~@ ~> ~~>
                          ("~" (rx (or ">" "=" "-" "@" "~>" (+ "~"))))
                          ;; __ ___ ____ _|_ __|____|_
                          ("_" (rx (+ (or "_" "|"))))
                          ;; Fira code: 0xFF 0x12
                          ("0" (rx (and "x" (+ (in "A-F" "a-f" "0-9")))))
                          ;; Fira code:
                          "Fl"  "Tl"  "fi"  "fj"  "fl"  "ft"
                          ;; The few not covered by the regexps.
                          "{|"  "[|"  "]#"  "(*"  "}#"  "$>"  "^="))
  ;; Enables ligature checks globally in all buffers. You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))

;; No longer necessary as Doom's Agda module includes this.
;(load! (let ((coding-system-for-read 'utf-8))
;         (shell-command-to-string "agda-mode locate")))

(after! dired (remove-hook 'dired-mode-hook 'dired-omit-mode))

(defun doom/ediff-init-and-example ()
  "ediff the current `init.el' with the example in doom-emacs-dir"
  (interactive)
  (ediff-files (concat doom-user-dir "init.el")
               (concat doom-emacs-dir "static/init.example.el")))

(define-key! help-map
  "di"   #'doom/ediff-init-and-example
  )

(after! company
  (map! :e "C-\t" #'company-complete
        :i "C-\t" #'company-complete
        :e "C-." #'company-complete
        :i "C-." #'company-complete))

(after! corfu

  (defun my/corfu-next-or-down (&optional n)
    "Move to next candidate, or quit if only one candidate exists.
  Falls through to whatever <down> is bound to outside corfu-map."
    (interactive "p")
    (if (= (length corfu--candidates) 1)
        (progn
          (corfu-quit)
          (call-interactively (or (key-binding (kbd "<down>")) #'next-line)))
      (corfu-next n)))

  (defun my/corfu-prev-or-up (&optional n)
    "Move to prev candidate, or quit if only one candidate exists.
  Falls through to whatever <up> is bound to outside corfu-map."
    (interactive "p")
    (if (= (length corfu--candidates) 1)
        (progn
          (corfu-quit)
          (call-interactively (or (key-binding (kbd "<up>")) #'previous-line)))
      (corfu-previous n)))

  ; Solution found by Claude - if we don't do this, Corfu won't
  ; register my modified commands as navigation.
  (add-to-list 'corfu-continue-commands 'my/corfu-next-or-down)
  (add-to-list 'corfu-continue-commands 'my/corfu-prev-or-up)

  ; To be consistent with corfu-next/prev, hide from M-x
  (put #'my/corfu-next-or-down 'completion-predicate #'ignore)
  (put #'my/corfu-prev-or-up 'completion-predicate #'ignore)

  (map! :ei "C-." #'completion-at-point)
  (map! :map 'corfu-map
        "<tab>" #'corfu-complete
        "C-TAB" #'corfu-reset
        "C-<tab>" #'corfu-reset
        "<down>" #'my/corfu-next-or-down
        "<up>" #'my/corfu-prev-or-up
        :e "C-\r" #'corfu-quit
        :e "C-<return>" #'corfu-quit
        :e ctl-tap #'corfu-quit
        :e ctl-tap-wsl #'corfu-quit
        :ei "M-RET" #'corfu-insert-separator)

  ; Make <escape> in corfu popup quit the popup
  ; https://github.com/emacs-evil/evil-collection/issues/676#issuecomment-1604386513
  (defvar my-corfu-override-keymap-alist '())
  (add-to-ordered-list 'emulation-mode-map-alists 'my-corfu-override-keymap-alist 0)
  (add-hook 'my-corfu-override-keymap-alist
            `(completion-in-region-mode . ,(define-keymap "<escape>" #'corfu-quit)))

  (setq corfu-max-width 80)

  (setq corfu-preselect 'valid)
  (setq +corfu-want-ret-to-confirm 't)
  (setq corfu-quit-at-boundary t)
  (setq corfu-quit-no-match t)

  ; The default is a bit too aggressive
  (setq corfu-auto-delay 0.48)

  (setq-hook! 'org-mode-hook corfu-auto-delay 1.5
                             corfu-auto-prefix 4)
  )

(load! "+tools")

;; Trying this out. Remove if disliked.
(setq highlight-nonselected-windows t)

(setq select-active-regions nil)

;(setq initial-frame-alist
;      (append initial-frame-alist '(
;        (left . ???)
;        (top . ???)
;        (width . 80)
;        (height . 80))))

;; https://old.reddit.com/r/emacs/comments/lwklvl/how_can_i_change_the_initial_window_size_of_emacs/
;; Set initial frame size and position
(defun my/set-initial-frame (base-factor-width base-factor-height)
  (let* (
    (a-width (* (display-pixel-width) base-factor-width))
        (a-height (* (display-pixel-height) base-factor-height))
        (a-left (truncate (/ (- (display-pixel-width) a-width) 2)))
    (a-top (truncate (/ (- (display-pixel-height) a-height) 2))))
    (set-frame-position (selected-frame) a-left a-top)
    (set-frame-size (selected-frame) (truncate a-width)  (truncate a-height) t)))

;; Moved into local files.
;(if (display-graphic-p)
;    (progn
;      (setq frame-resize-pixelwise t)
;      (my/set-initial-frame 0.30 0.35)))

; Updated version
;; my/default-frame-dims was moved to init.el.

(defun my/set-frame-dims (dims)
  (setq frame-resize-pixelwise t)
  (let ((left (truncate (alist-get 'left dims)))
        (top (truncate (alist-get 'top dims)))
        (width (truncate (cdr (alist-get 'width dims))))
        (height (truncate (cdr (alist-get 'height dims)))))
    (set-frame-position (selected-frame) left top)
    (set-frame-size (selected-frame) width height t)))

(defvar my/base-factor-width 0.30 "Percentage of screen to set default frame width to")
(defvar my/base-factor-height 0.35 "Percentage of screen to set default frame height to")

; Set the base factor vars and call this function in the local config.
(defun my/setup-frame-dims ()
  (defun my/setup-frame-dims--apply ()
    (let ((dims (my/default-frame-dims my/base-factor-width my/base-factor-height)))
      (my/set-frame-dims dims)
      (setf (alist-get (window-system) window-system-default-frame-alist) dims))
    )

  (setq frame-resize-pixelwise t)
  (if (daemonp)
      (add-hook 'server-after-make-frame-hook
                (defun my/setup-frame-dims-late (&optional _)
                  (when (display-graphic-p)
                    (my/setup-frame-dims--apply)
                    (remove-hook 'server-after-make-frame-hook #'my/setup-frame-size-late))))
    (when (display-graphic-p)
      (my/setup-frame-dims--apply)
      ;(add-hook 'window-setup-hook
      ;          (defun my/setup-frame-dims-late (&optional _)
      ;            (when (display-mouse-p)
      ;              (my/setup-frame-dims--apply)
      ;              (remove-hook 'window-setup-hook #'my/setup-frame-size-late))
      ;            ))
      )))

(setq frame-resize-pixelwise t)

;; Created by Claude
;; Doom only sets this outside daemon mode. It stops later font changes
;; from resizing the frame to a whole number of rows and columns.
(when (daemonp)
  ;; This isn't really recommended, but it happens to be consistent
  ;; with my expected behavior from the older code resizing manually late.
  (setq frame-inhibit-implied-resize
        (if (and my/frame-width-base-factor my/frame-height-base-factor)
            'force
          t))
        'force)

;;;; Skipped when the base factors are unset, e.g. on sites still using
;;;; `my/setup-frame-dims'.
;;(when (and (daemonp)
;;           my/frame-width-base-factor
;;           my/frame-height-base-factor)
;;  ;; Daemon frames must know the font at creation time, or the pixel size from
;;  ;; `default-frame-alist' is converted to rows/columns using the system font.
;;  (add-hook 'doom-after-init-hook
;;            (defun my/daemon-set-frame-font-h ()
;;              (when doom-font
;;                (setf (alist-get 'font default-frame-alist)
;;                      (font-xlfd-name doom-font)))))
;;  ;; The first client frame still comes out slightly small, so restore the
;;  ;; exact size once, after Doom's own hooks have run.
;;  (add-hook 'server-after-make-frame-hook
;;            (defun my/daemon-fix-first-frame-size-h ()
;;              (when (display-graphic-p)
;;                (let ((dims (my/default-frame-dims my/frame-width-base-factor
;;                                                   my/frame-height-base-factor)))
;;                  (set-frame-size nil
;;                                  (cdr (alist-get 'width dims))
;;                                  (cdr (alist-get 'height dims))
;;                                  t))
;;                (remove-hook 'server-after-make-frame-hook
;;                             #'my/daemon-fix-first-frame-size-h)))
;;            90))


(when (cl-some(lambda (arg)
           (string-match-p "ediff" arg))
         command-line-args)
  ;(remove-hook 'window-setup-hook #'doom-init-ui-h)
  (remove-hook 'doom-init-ui-hook #'+dashboard-init-h)
)

(after! ediff
  (setq ediff-window-setup-function 'my/ediff-setup-windows-plain)
  ;(setq ediff-merge-split-window-function 'split-window-vertically)
)

(load! "+lang")

(setq which-key-show-transient-maps t)

;(setq which-key-paging-prefixes '(
;                                  "C-x"
;                                  "C-x r"
;                                  "C-x t"
;                                  "C-x v"
;                                  "C-x w"
;                                  "C-h"
;                                  "<ESC>"))
;
;(after! which-key
;  ; Almost the same as above + which-key-paging-key, but works with leader key.
;  ; It does however require which-key-paging-key to already be set, and thus depends
;  ; on which-key already being loaded.
;  (defun map-which-key-paging-leader-prefixes (keys &optional map)
;    (seq-doseq (key keys)
;      (let ((chord (if (string-empty-p key) which-key-paging-key (concat key " " which-key-paging-key)))
;            (map-or-default (or map 'which-key-mode-map)))
;        (map! :leader :map map-or-default chord #'which-key-C-h-dispatch))))
;
;  (defmacro map-which-key-paging-localleader-prefixes (mode-map keys &optional package)
;    (let ((package-list (or package '())))
;      `(after! ,package-list
;         (seq-doseq (key ,keys)
;            (let ((chord (if (string-empty-p key) which-key-paging-key (concat key " " which-key-paging-key))))
;              (map! :localleader :map ,mode-map chord #'which-key-C-h-dispatch))))))
;
;  (map-which-key-paging-leader-prefixes `("" "h" "p" "w" "b" "z" "[" "]" ,alt-tap))
;
;  (map-which-key-paging-localleader-prefixes org-mode-map '("") org)
;  (map-which-key-paging-leader-prefixes '("C-v") 'org-mode-map)
;)


; If opening a directory that is detected to be a project
; (as all git repos should be),
; I want to automatically open a workspace associated with it.


(setq +workspaces-switch-project-function #'dired)

(defvar my-session-file nil)

(defun my/project-session-key (project-root)
  (secure-hash 'sha1 (file-truename project-root))
  )

(defun my/session-file (project-name project-root)
  (let* ((dir (file-name-directory (doom-session-file))))
    (concat dir project-name "-" (my/project-session-key project-root)))
  )

(add-hook! 'window-setup-hook
  (defun my-init-project-workspace ()
    (when (and (stringp dired-directory) (equal (doom-project-root) dired-directory))
      (setq my-session-file (my/session-file (doom-project-name) (doom-project-root)))
      (when (file-exists-p my-session-file)
        (doom/load-session my-session-file)
        )
      (+workspaces-switch-to-project-h))
    (remove-hook 'window-setup-hook #'my-init-project-workspace)))

(add-hook! '(find-file-hook kill-emacs-hook delete-frame-functions)
  (when my-session-file
    (doom/save-session my-session-file)))

;(add-hook! 'doom-first-file-hook
;  ;(when-let ((name (doom-project-name)))
;  (when (equal (doom-project-root) dired-directory)
;    (let ((dir dired-directory))
;      (add-hook! 'window-setup-hook
;        ;(+workspace-switch (doom-project-name) t)
;        ;(dired dir)))))
;        (defun my-init-workspace ()
;          (+workspaces-switch-to-project-h)
;          (remove-hook 'window-setup-hook #'my-init-workspace))))))
    ; Modified from +workspace-switch
    ;(unless (+workspace-exists-p name)
    ;  (+workspace-new name))
    ;(let ((old-name (+workspace-current-name)))
    ;  (unless (equal old-name name)
    ;    (setq +workspace--last
    ;          (or (and (not (+workspace--protected-p old-name))
    ;                   old-name)
    ;              +workspaces-main))
    ;    ;(persp-frame-switch name)
    ;    )
    ;  (equal (+workspace-current-name) name))))


;; Suggested by Claude.
;; The initial buffer when starting emacs with a file does not seem
;; to get added to the workspace.
;; This ends up messing up tabs, since doom configures tabs to be
;; workspace-specific.
(add-hook 'doom-init-ui-hook
          (defun +my/workspaces-add-startup-buffers-h ()
            "Add buffers opened before `persp-mode' started to this workspace."
            (when (and file-name-history (bound-and-true-p persp-mode))
              (persp-add-buffer
               (seq-filter (lambda (buf)
                             (or (buffer-file-name buf)
                                 (eq (buffer-local-value 'major-mode buf) 'dired-mode)))
                           (buffer-list))
               (get-current-persp) nil nil)))
          90) ; run after `persp-mode' is enabled


(load! "+term")


; If using flyspell, their bindings are overly aggressive
(setq flyspell-mode-map (make-sparse-keymap))

(after! jinx
  (setq jinx-languages "en_US-large")

  ;; Import any ispell LocalWords already in the file so they're honoured by jinx.
  (add-hook! 'jinx-mode-hook
    (defun +jinx-load-ispell-localwords-h ()
      (require 'ispell)
      (when-let* ((words (save-excursion
                           (goto-char (point-min))
                           (cl-loop while (search-forward ispell-words-keyword nil t)
                                    collect (string-trim
                                             (buffer-substring-no-properties
                                              (point) (line-end-position)))))))
        (let ((merged (mapconcat #'identity words " ")))
          (setq jinx-local-words (concat jinx-local-words merged))
          (setq jinx--session-words (append jinx--session-words (split-string merged)))))))

  (when (modulep! :completion vertico)
    (after! vertico-multiform
      (add-to-list 'vertico-multiform-categories
                   '(jinx grid
                     (vertico-grid-annotate . 20)
                     (vertico-count . 4)))))
  )

(setq dtrt-indent-min-relevant-lines 1)

(defcustom my/wsl-distro-name "archlinux"
  "WSL distribution name for constructing wsl.localhost file URLs."
  :type 'string)

(defun my/browse-url-wsl (url &optional new-window)
  "Like `browse-url-generic', but converts file: URLs for Windows access.
Paths under /mnt/<drive>/ are treated as Windows drive paths; all others
are served via wsl.localhost using `my/wsl-distro-name'."
  (browse-url-generic
   (if (string-prefix-p "file:" url)
       (let ((path (url-filename (url-generic-parse-url url))))
         (if (string-match "^/mnt/\\([a-zA-Z]\\)\\(/.*\\)?$" path)
             (format "file:///%s:%s"
                     (upcase (match-string 1 path))
                     (or (match-string 2 path) "/"))
           (format "file://///wsl.localhost/%s%s"
                   my/wsl-distro-name path)))
     url)
   new-window))


(after! tramp
  ;;(setq tramp-shell-prompt-pattern
  ;;      "\\(?:^\\|\\r\\)[^]#$%>\\n]*#?[]#$%>].* *\\(^\\[[0-9;]*[a-zA-Z] *\\)*")
  ;;      "\\(?:^\\|\\r\\)\\(?:[ \t]*\\r?\\n\\)*[^]#$%>\n]*#?[]#$%>].* *\\(^\\[[0-9;]*[a-zA-Z] *\\)*")
  ;;      (concat
  ;;       "\\(?:"
  ;;       "^[^@\n]+@[^ \n]+ MINGW64 [^\n]*\r?\n\\$ *"
  ;;       "\\)\\|\\(?:"
  ;;       "\\(?:^\\|\r\\)[^]#$%>\n]*#?[]#$%>].* *\\(?:^\\[[0-9;]*[a-zA-Z] *\\)*"
  ;;       "\\)"))

  ;; Not currently necessary, but I already created it.
  (setq tramp-shell-prompt-pattern
        (rx
         ;(?? (seq
         ;    (| bol "\r")
         ;    (+ (not (any "@\n"))) "@"
         ;    (+ (not (any " \n"))) " MINGW64 "
         ;    (* (not "\n")) (? "\r") "\n" eol (* " ")))
         ;(??
         ; (| bol "\r")
         ; (* alpha)
         ; ": cannot set terminal process group (-1): Inappropriate ioctl for device"
         ; (* (not "\n")) (? "\r") "\n" eol (* " ")
         ; )
         ;(??
         ; (| bol "\r")
         ; (* alpha)
         ; ": no job control in this shell"
         ; (* (not "\n")) (? "\r") "\n" eol (* " ")
         ; )
         (| bol "\r")
         (* (* blank) (? "\r") "\n")
         (* (not (any "\n#$%>]")))
         (? "#") (any "#$%>]") (* (not "\n")) (* " ")
         (* "\e[" (? "?") (* (any digit ";")) letter (* " "))
         ))

  ;; Seems to be causing issues with connections to other sh-compatible shells like
  ;; ash on busybox.
  ;; Can add these to tramp-remote-shell-args for sshwsl, but strangely seems to be working
  ;; without them now. As best as I can tell from logs, since we set
  ;; remote-shell to zsh in that method, the only use of sh is as
  ;; the encoding shell, which is local (and seems to work despite lacking extra args).
  ;; Update: If we wanted to use sh for remote-shell (for some reason),
  ;; adding the extra args directly to remote-shell (NOT remote-shell-args; doesn't seem to be enough)
  ;; seems to work.
  ;;
  ;; These arguments are essential for -T working with wsl; we either need to set them up here or add them manually
  ;; to tramp-remote-shell.
  ;; The necessary arguments for bash and zsh are already built in -
  ;; but any deviations in tramp-remote-shell from their regex would need to be accounted for here.
  ;;(after! tramp-sh
  ;;  (push `(,(rx (| bos "/") "sh" eos) . "-noediting -norc -noprofile") tramp-sh-extra-args))

  (add-to-list
   'tramp-methods
   `("sshwsl" (tramp-login-program "ssh")
     (tramp-login-args
      (("-l" "%u") ("-p" "%p") ("%c") ("-e" "none") ("-T")
       ("-o"
        ;; If the Windows SSH Server is using Git Bash as the shell,
        ;; this is necessary to ensure WSL paths don't get messed up
        ;; (especially if remote-shell is an absolute path, but concerned about any file's absolute path).
        ;; This trick, created by Claude,
        ;; lets the command work regardless of whether the target shell on Windows is powershell or msys.
        ,(concat
          "RemoteCommand=\""
          (replace-regexp-in-string
           "\"" "\\\\\""
           (replace-regexp-in-string
            "\\\\" "\\\\\\\\"
            "echo \\\" >/dev/null; export MSYS2_ARG_CONV_EXCL='*'; export MSYS_NO_PATHCONV=1; : '\" >$null; $null=\"'\\\"; "))
          ;; Updated based on Claude's fix to wsl method.
          "wsl.exe -e sh -c \\\"exec 2>&1; exec env HISTFILE=/dev/null PS1='$ ' %l\\\"\""))
       ("%h")))
     (tramp-async-args (("-q"))) (tramp-remote-shell "zsh")
     (tramp-remote-shell-login ("-l")) (tramp-remote-shell-args ("-c"))))

  ;; Chaining with ssh doesn't seem to work, so use sshwsl instead.
  ;; For that reason, at the moment this is more a cool idea than particularly useful.
  (add-to-list
   'tramp-methods
   '("wsl" (tramp-login-program "wsl")
     (tramp-login-args
      (("-d" "%h")
       ;; This piece figured out by Claude.
       ;; Shells write prompts to stderr and command output to stdout, and
       ;; wsl.exe relays those as two independent streams, so the prompt can
       ;; overtake the output of the previous command.  Tramp then never sees
       ;; the end-of-output prompt at the end of the buffer.  Merge stderr into
       ;; stdout on the Linux side, before wsl.exe sees them.
       ("sh -c \"exec 2>&1; exec env HISTFILE=/dev/null PS1='$ ' %l\"")
       ))
     (tramp-remote-shell "zsh")
     ))
  )

(unless (featurep :system 'windows)
  (use-package! msgpack :defer t)
  (use-package! tramp-rpc :after tramp :defer-incrementally msgpack))


(when (featurep :system 'windows)
  ;; I am encountering an error when running doom in windows terminals:
  ;; 'recentering a window that does not display current buffer'.
  ;; The error is raised by recentering code called by set-screen-color,
  ;; when called by w32-tty-setup-colors.
  ;; I was able to track down that this happens when using doom dashboard,
  ;; but I have no idea why.
  ;; Emacs is usable after this error, but it messes up the remainder
  ;; of the tty-setup-hook, which I depend on.
  ;; I am pretty sure this is a bug, but not sure whose.
  ;; In any case, suppressing the error near the source seems to work.
  (advice-add 'set-screen-color :around
              (lambda (orig-fun &rest args)
                (condition-case nil
                    (apply orig-fun args)
                  (error nil))))
  )


;; I have tracked down that because of
;; https://github.com/microsoft/wslg/issues/894,
;; it is possible for diff-hl to indirectly
;; cause focus to repeatedly be lost, due to
;; continuously triggering wsl.
;; Note this doesn't really solve 894;
;; the best for now is still to keep a WSL terminal open.
;; But the worst of the focus being lost repeatedly
;; at random times seems attributable to this.
(when (featurep :system 'windows)
  ;; Suggested by Google
  (defadvice! my/diff-hl-not-wsl-p ()
    :before-while #'turn-on-diff-hl-mode
    (let ((path (or buffer-file-name default-directory)))
      (not (and path
                (string-match-p
                 "\\`\\(?://\\|\\\\\\\\\\)\\(?:wsl\\$\\|wsl\\.localhost\\)"
                 path)))))
  )




; Must be at end of file
;
(when (file-exists-p "~/.doom.d/config.local.el")
  (load! "config.local" doom-user-dir))
(when (file-exists-p (concat doom-user-dir "local/config.el"))
  (load! "config" (concat doom-user-dir "local")))
