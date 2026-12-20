;;; modules/editor/my-modal/autoload/hscroll.el -*- lexical-binding: t; -*-

(require 'my-no-evil-hscroll)

;;;###autoload
(defun my-scroll-left (&optional arg)
  "Scroll the window ARG columns to the left.
Default for ARG is window width minus 2.

Like `scroll-right', but never locks automatic scrolling.
"
  (interactive "P")
  (evil-with-hproject-point-on-window
    (scroll-right arg)))

;;;###autoload
(defun my-scroll-right (&optional arg)
  "Scroll the window ARG columns to the right.
Default for ARG is window width minus 2.

Like `scroll-left', but never locks automatic scrolling."
  (interactive "P")
  (evil-with-hproject-point-on-window
    (scroll-left arg)))

;;;###autoload
(defun my-scroll-left-screen (&optional arg)
  "Scrolls the window to the left.
If arg is non-nil, this is in units of half-screenwidths,
arg times if arg is an integer.
Otherwise calls `my-scroll-left'."
  (interactive "P")
  (if arg
      (evil-scroll-left (when (integerp arg) arg))
    (my-scroll-left)))

;;;###autoload
(defun my-scroll-right-screen (&optional arg)
  "Scrolls the window to the right.
If arg is non-nil, this is in units of half-screenwidths,
arg times if arg is an integer.
Otherwise calls `my-scroll-right'."
  (interactive "P")
  (if arg
      (evil-scroll-right (when (integerp arg) arg))
    (my-scroll-right)))
