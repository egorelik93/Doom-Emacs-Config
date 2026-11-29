;;; user-lisp/my-modeline.el -*- lexical-binding: t; -*-

(require 'doom-lib)
(require 'doom-modeline)

(defvar-local my-doom-modeline-buffer-file-name--relative-with-project nil)
(defvar-local my-doom-modeline-buffer-file-name--truncate-with-project nil)
(defvar-local my-doom-modeline-buffer-file-name--relative-with-project-limit 0)

(defsubst my-doom-modeline-get-buffer-file-name ()
  (if (<= (window-total-width) my-doom-modeline-buffer-file-name--relative-with-project-limit)
      my-doom-modeline-buffer-file-name--truncate-with-project
    my-doom-modeline-buffer-file-name--relative-with-project))

(defun my-doom-modeline-window-size-change-update-buffer-name (&rest _)
  (when buffer-file-name
    (setq doom-modeline--buffer-file-name (my-doom-modeline-get-buffer-file-name))))
;; Same hooks that #'doom-modeline-window-size-change uses.
(add-hook 'after-revert-hook #'my-doom-modeline-window-size-change-update-buffer-name)
(add-hook 'buffer-list-update-hook #'my-doom-modeline-window-size-change-update-buffer-name)
(add-hook 'window-size-change-functions #'my-doom-modeline-window-size-change-update-buffer-name)

(defun my-doom-modeline-buffer-file-name--propertize (file-name)
  (propertize file-name
              'mouse-face 'mode-line-highlight
              'help-echo (concat buffer-file-truename
                                 (unless (string= (file-name-nondirectory buffer-file-truename)
                                                  (buffer-name))
                                   (concat "\n" (buffer-name)))
                                 "\nmouse-1: Previous buffer\nmouse-3: Next buffer")
              'local-map mode-line-buffer-identification-keymap)
  )

;; My preferred alternative to any of the built-in styles.
;; Shows path relative to and including the project,
;; but truncates if window is too small.
;; Relies on above code to update on window size changes.
(defadvice! my-doom-modeline-buffer-file-name ()
  "Propertize file name based on `doom-modeline-buffer-file-name-style'."
  :override #'doom-modeline-buffer-file-name
  (let* ((buffer-file-name (doom-modeline--format-buffer-file-name))
         (buffer-file-truename (doom-modeline--format-buffer-file-truename buffer-file-name)))

    (setq my-doom-modeline-buffer-file-name--relative-with-project
          (my-doom-modeline-buffer-file-name--propertize
           (doom-modeline--buffer-file-name-relative buffer-file-name buffer-file-truename t)))
    (setq my-doom-modeline-buffer-file-name--truncate-with-project
          (my-doom-modeline-buffer-file-name--propertize
           (doom-modeline--buffer-file-name buffer-file-name buffer-file-truename 'shrink 'shrink 'hide)))
    (setq my-doom-modeline-buffer-file-name--relative-with-project-limit
          (+ (string-width my-doom-modeline-buffer-file-name--relative-with-project) 45))
    (setq-local doom-modeline-window-width-limit
                (+ (string-width my-doom-modeline-buffer-file-name--truncate-with-project) 45))

    (my-doom-modeline-get-buffer-file-name)))

(provide 'my-modeline)
