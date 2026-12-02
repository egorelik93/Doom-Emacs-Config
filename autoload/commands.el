;;; autoload/interactive.el -*- lexical-binding: t; -*-

;; Created just because I need this interactively a lot.
;;;###autoload
(defun copy-buffer-file-name (&optional full-path)
  (interactive "P")
  (if full-path
      (kill-new (buffer-file-name))
    (kill-new (buffer-name))
  ))

;; Similar scenarios as above
;;;###autoload
(defun my/org-copy-link-to-pos ()
  (interactive)
  (kill-new (format "[[file:%s::%i]]"
                    (abbreviate-file-name (buffer-file-name))
                    (line-number-at-pos)))
  )
