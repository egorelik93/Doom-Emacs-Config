;;; org.el -*- lexical-binding: t; -*-

(defconst my-org-zwsp-placeholder "\uF8F0")


(setq org-return-follows-link t)


(after! '(org evil)
  (advice-add #'org-mode-restart :around
              (lambda (orig-fn)
                (let ((current-evil-state evil-state))
                  (funcall orig-fn)
                  (unless (eq current-evil-state evil-state)
                      (evil-change-state current-evil-state)))))
  )


(use-package! mixed-pitch
  :hook (org-mode . mixed-pitch-mode)
  :config

  (setq mixed-pitch-set-height t)
  (setq mixed-pitch-cursor-type nil)

  (dolist (face '(my-org-block-languageless-face
                  my-org-example-block-face
                  ;;Unclear if these have an effect, or if we want that.
                  ;;org-list-dt
                  ;;org-indent
                  ;;org-checkbox
                  ))
    (add-to-list 'mixed-pitch-fixed-pitch-faces face))

    (defun my/org-fix-list-indentation-face ()
      "Force leading whitespace before Org list bullets to use `fixed-pitch'."
      (font-lock-add-keywords
       ;; Can also set this on per-buffer basis with nil,
       ;; but then this function must be on a hook *in :init*.
       'org-mode
       ;; This version suggested by Google. Claude also suggested something similar.
       '(("^\\([ \t]+\\)\\([-+*]\\|[0-9]+[.)]\\)[ \t]+"
          (1 'fixed-pitch prepend)))
       'append)
      )
    (my/org-fix-list-indentation-face)
  )


(defun +org-capture/open-frame-ms (&optional initial-input key)
  "Opens the org-capture window in the current frame, closing it once
you're done. This can be called from an external script on Windows."
  (interactive)
  (when (and initial-input (string-empty-p initial-input))
    (setq initial-input nil))
  (when (and key (string-empty-p key))
    (setq key nil))
  (let* ((frame-title-format "")
         (frame (selected-frame)))

    (when (not (+org-capture-frame-p))
      (modify-frame-parameters nil +org-capture-frame-parameters))
    (with-selected-frame frame
      (require 'org-capture)
      (doom/reload-font)
      (condition-case ex
          (letf! ((#'pop-to-buffer #'switch-to-buffer))
            (switch-to-buffer (doom-fallback-buffer))
            (let ((org-capture-initial initial-input)
                  org-capture-entry)
              (when (and key (not (string-empty-p key)))
                (setq org-capture-entry (org-capture-select-template key)))
              (funcall +org-capture-fn)))
        ('error
         (message "org-capture: %s" (error-message-string ex))
         (delete-frame frame))))))

;(advice-add #'org-capture-select-template :before (lambda (&rest _) (doom/reload-font)))
;(add-hook! org-capture-mode-hook (lambda (_) (doom/reload-font)))


(defun my-dashboard/org-roam-node-find (&optional arg)
  "Wrapper around org-roam-node-find compatible with doom dashboard"
  (interactive "P")
  (org-roam-node-find arg))

(when (boundp '+dashboard-menu-sections)
  (insert-into-list +dashboard-menu-sections 3
                    `("Find org-roam node"
                      :icon (nerd-icons-icon-for-mode 'org-mode :face '+dashboard-menu-title)
                      :when (modulep! :lang org +roam)
                                        ;:face (:inherit (+dashboard-menu-title bold))
                      :key ,(concat doom-leader-alt-key " " (key-description (where-is-internal #'org-roam-node-find doom-leader-map t)))
                      :action my-dashboard/org-roam-node-find)))

(after! org-protocol
  ;(advice-add #'org-capture-select-template
  ;            :around
  ;            (lambda (fn &rest args)
  ;              (condition-case err
  ;                  (apply fn args)
  ;                (user-error
  ;                 (when (string= (cadr err) "Abort")
  ;                   (server-edit)
  ;                   nil)))))

  (advice-add #'org-protocol-check-filename-for-protocol :before (lambda (&rest _) (doom/reload-font)))
  )

;(add-hook 'org-capture-mode-hook (lambda () (redisplay t)))

;; The standard org--mathp advice on texmathp breaks laas
(defun my/org--math-p (orig-texmathp &rest args)
  (apply orig-texmathp args))

; Modified from laas-org-mathp
(defun my/org-mathp ()
  "Determine whether the point is within a LaTeX fragment or environment."
  (and
   (or (org-inside-LaTeX-fragment-p)
       (eq (org-element-type (org-element-at-point)) 'latex-environment))
   (letf! ((#'org--math-p #'my/org--math-p))
     (texmathp)))
)

(after! org
  ; Taken from doom org module;
  ; since it uses evil-org-mode package,
  ; my redirect-evil-to-boon doesn't automatically apply.
  (map! :mode org-mode
        ;; more intuitive RET keybinds
        :m "RET"      #'+org/dwim-at-point
        :m "<return>" #'+org/dwim-at-point
        :i "RET"      #'+org/return
        :i "<return>" #'+org/return
        :i [S-return] #'+org/shift-return
        :i "S-RET"    #'+org/shift-return)

  ;; org mandates a tab-width of 8 for display purposes.
  ;; I don't care about that, but I do want TAB to insert
  ;; a more normal number of spaces.
  (add-hook 'org-mode-hook #'override-soft-tab-mode)

  ;; Modified from org-cdlatex-math-modify
  (defun my/org-cdlatex-math-modify-word-default (&optional _arg)
  "Execute `my/cdlatex-math-modify-word-default' in LaTeX fragments.
Revert to the normal definition outside of these fragments."
  (interactive "P")
  (if (org-inside-LaTeX-fragment-p)
      (call-interactively 'my/cdlatex-math-modify-word-default)
    (let (org-cdlatex-mode)
      (call-interactively (key-binding (vector last-input-event))))))

  (defun my/org-latex-smart-text-space ()
    "In math mode, wrap the preceding word in \\mathrm{}; otherwise insert a space.
Does not fire on single-letter words or on the argument of a \\command."
    (interactive)
    (my/latex-smart-text-space-common #'org-self-insert-command))

  (defun my/org-cdlatex-math-symbol ()
    (interactive)
    (if (my/org-mathp)
        (call-interactively #'cdlatex-math-symbol)
      (call-interactively #'org-self-insert-command)
      )
    )

  (map! :map org-cdlatex-mode-map
        "C-c {" nil
        "'" #'my/org-cdlatex-math-modify-word-default
        "`" #'my/org-cdlatex-math-symbol
        "SPC" #'my/org-latex-smart-text-space
        :localleader
        "{" #'org-cdlatex-environment-indent
        )

  ;; Not sure I'd ever actually use this. But it makes me feel better
  ;; about using raw zwsp as an escape character to be stripped out.
  ;; Both of these are used by the filter code lower down to try and explicitly produce zwsp.
  (add-to-list 'org-entities-user
               '("zwsp" "\\hspace{0pt}" nil "&ZeroWidthSpace;" "" "" "\u200B"))
  ;; Do not use directly
  (add-to-list 'org-entities-user
               `("zwspinternal" "\\hspace{0pt}" nil "&ZeroWidthSpace;" "" "" ,my-org-zwsp-placeholder))


  ;; Discovered this feature after searching
  (add-hook! 'org-mode-local-vars-hook
    (when org-startup-with-link-previews
      (org-link-preview-region)))


  (require 'my-org-fontify-workaround)


  (defface my-org-block-languageless-face '((t :inherit org-block))
    "Face for org blocks with no language specified")
  (push '("" my-org-block-languageless-face) org-src-block-faces)

  (defface my-org-example-block-face '((t :inherit org-block))
    "Face for org example blocks"
    )

  ;; Created by Claude
  (defun my/org-example-block-p (body-start)
    "Non-nil if the block body starting at BODY-START belongs to an example block."
    (save-excursion
      (goto-char body-start)
      (forward-line -1)
      (looking-at-p "[ \t]*#\\+begin_example\\b")))

  ;; This trick allows us to separately color example blocks from src blocks.
  ;; We can probably use the same mechanism to extend it to export and maybe
  ;; other blocks if we were so inclined.
  (defun my/org-fontify-example-block (orig-fn lang start end)
    (if (my/org-example-block-p start)
        (let ((org-src-block-faces
               (cons '("" my-org-example-block-face) org-src-block-faces)))
        (funcall orig-fn "" start end))
    (funcall orig-fn lang start end)))
  (advice-add 'org-src-font-lock-fontify-block :around #'my/org-fontify-example-block)


  (defun my/org-set-created-property ()
    "Set CREATED property with current timestamp if not already set."
    (unless (org-entry-get nil "CREATED")
      (org-set-property "CREATED"
                        (format-time-string "[%Y-%m-%d %a %H:%M]"))))

  (defun my/org-set-created-property-if-chronological ()
    (when (member "chronological" (org-get-tags))
      (my/org-set-created-property)
      ))
  (add-hook 'org-insert-heading-hook #'my/org-set-created-property-if-chronological)

  (when (modulep! :lang org +roam)
    (add-to-list 'org-capture-templates
                 '("r" "Org-Roam Node" entry
                   (function org-roam-capture)
                   ""
                   :immediate-finish t)))


  (when (modulep! :lang org +roam)
    ;; May not need this anymore if using vulpea v2
    (defun my/org-roam-buffer-tags-get ()
      (let ((node (org-roam-node-at-point)))
        (if (org-roam-node-p node)
            (org-roam-node-tags node)
          nil)
        )
      ))

  (when (bound-and-true-p org-automate-directories)
    (add-hook 'org-mode-hook #'org-automate-mode))

  (defun my/org-chronological-add-dates ()
    "Add dates to headers in chronological buffers."
    (save-excursion
      (goto-char (point-min))
      (let* ((tags (org-get-tags))
             (chronological (member "chronological" tags))
             )
        (when chronological
          (org-map-entries
           (lambda ()
             (unless (org-entry-get nil "CREATED")
               (org-set-property "CREATED"
                                 (format-time-string "[%Y-%m-%d %a %H:%M]"))
               )
             ))))))
  (add-hook 'org-automate-file-update-hook #'my/org-chronological-add-dates)

  (when (and (modulep! :lang org) (modulep! :tools vulpea))
    ; Modified from https://www.d12frosted.io/posts/2021-01-16-task-management-with-roam-vol5

    (defun my/vulpea-todo-p ()
      "Return non-nil if current buffer has any todo entry.

TODO entries marked as done are ignored, meaning the this
function returns nil if current buffer contains only completed
tasks."
      (when
          ;; Based on vulpea-auto-tag
          (save-excursion
            (goto-char (point-min))
            (let (case-fold-search)
              (re-search-forward "\\* \\(TODO\\|WAIT\\|STARTED\\|CYCLIC\\|PROJ\\|SOMEDAY\\)" nil t)))
        (seq-find                                 ; (3)
         (lambda (type)
           (eq type 'todo))
         (org-element-map                         ; (2)
             (org-element-parse-buffer 'headline) ; (1)
             'headline
           (lambda (h)
             (org-element-property :todo-type h))))))

    (defvar my/vulpea-todo-update-hook)

    (defun my/vulpea-todo-update-tag ()
      "Update todo tag in the current buffer."
      (save-excursion
        (goto-char (point-min))
        (let* ((tags (vulpea-buffer-tags-get t))
               ;;(tags (my/org-roam-buffer-tags-get))
               ;;(original-tags tags)
               (tagged (and (member "todo" tags)))
               )

          (if (my/vulpea-todo-p)
              ;;  (when (not (seq-contains-p tags "todo"))
              ;;    (org-roam-tag-add '("todo")))
              ;;(when (seq-contains-p tags "todo")
              ;;  (org-roam-tag-remove '("todo")))
              (when (not tagged)
                (vulpea-buffer-tags-add "todo")
                (run-hooks 'my/vulpea-todo-update-hook)
                )
            (when tagged
              (vulpea-buffer-tags-remove "todo")
              (run-hooks 'my/vulpea-todo-update-hook)
              )
            )
          )))

    (defun my/vulpea-todo-files ()
      "Return a list of note files containing 'todo' tag." ;
      (seq-uniq
       (seq-map
        #'vulpea-note-path
        (vulpea-db-query-by-tags-some '("todo"))
      ;  #'car
      ;  (org-roam-db-query
      ;   [:select [nodes:file]
      ;    :from tags
      ;    :left-join nodes
      ;    :on (= tags:node-id nodes:id)
      ;    :where (like tag (quote "%\"todo\"%"))])
      )))

    (defun my/vulpea-agenda-files-update (&rest _)
      "Update the value of `org-agenda-files'."
      (setq org-agenda-files (my/vulpea-todo-files)))

    (add-hook 'org-automate-file-update-hook #'my/vulpea-todo-update-tag)

    (advice-add 'org-agenda :before #'my/vulpea-agenda-files-update)
    (advice-add 'org-todo-list :before #'my/vulpea-agenda-files-update)
    )
  )

; Move this to V, to make room for vulpea
(map! :leader :prefix "n" :desc "View search" "V" #'org-search-view)


;;; Vulpea TODO aggregation
;; Created by Claude Code

(defvar my/vulpea-aggregate-todo-file nil
  "Path where aggregated vulpea TODOs are written. Set in config.local.el.")

(defvar my/vulpea-aggregate-timer nil)

(defvar my/vulpea-aggregate-dirty nil
  "Non-nil when the aggregated TODO file may be out of date.")

(defvar my/vulpea-aggregate-exclude-tag "todos-aggregate-exclude"
  "Vulpea tag that opts a note out of TODO aggregation.")

(defun my/vulpea--entry-planning-line ()
  "Return the raw planning line for the heading at point, or nil."
  (save-excursion
    (forward-line 1)
    (when (looking-at-p org-planning-line-re)
      (string-trim
       (buffer-substring-no-properties (line-beginning-position)
                                       (line-end-position))))))

(defun my/vulpea--entry-properties-drawer ()
  "Return a formatted PROPERTIES drawer string for the heading at point, or nil."
  (let ((props (org-entry-properties nil 'standard)))
    (when props
      (concat "  :PROPERTIES:\n"
              (mapconcat (lambda (p) (format "  :%s: %s" (car p) (cdr p)))
                         props "\n")
              "\n  :END:"))))

(defun my/vulpea--extract-todos (file)
  "Return a list of todo plists for all active TODOs in FILE."
  (with-current-buffer (find-file-noselect file)
    (org-with-wide-buffer
     (let (results)
       (org-map-entries
        (lambda ()
          (let ((kw (org-get-todo-state)))
            (when (and kw (not (member kw org-done-keywords)))
              (push (list :keyword kw
                          :title   (org-get-heading t t t t)
                          :tags    (org-get-tags nil t)
                          :plan    (my/vulpea--entry-planning-line)
                          :props   (my/vulpea--entry-properties-drawer))
                    results))))
        t nil)
       (nreverse results)))))

(defun my/vulpea-aggregate-stale-p ()
  "Return non-nil if the aggregate file is missing or older than any todo source file."
  (or (not (file-exists-p my/vulpea-aggregate-todo-file))
      (let ((agg-mtime (file-attribute-modification-time
                        (file-attributes my/vulpea-aggregate-todo-file))))
        (seq-some (lambda (f)
                    (time-less-p agg-mtime
                                 (file-attribute-modification-time
                                  (file-attributes f))))
                  (my/vulpea-todo-files)))))

(defun my/vulpea-aggregate-todos ()
  "Collect active TODOs from vulpea todo files and write to `my/vulpea-aggregate-todo-file'.
Skips the write when called non-interactively and nothing has changed."
  (interactive)
  (cond
   ((not my/vulpea-aggregate-todo-file)
    (when (called-interactively-p 'any)
      (user-error "Set my/vulpea-aggregate-todo-file in config.local.el")))
   ((and (not my/vulpea-aggregate-dirty)
         (not (called-interactively-p 'any))
         (not (my/vulpea-aggregate-stale-p)))
    nil)
   (t
    (condition-case err
        (let ((notes (seq-remove
                      (lambda (n)
                        (member my/vulpea-aggregate-exclude-tag (vulpea-note-tags n)))
                      (vulpea-db-query-by-tags-some '("todo"))))
              (seen  (make-hash-table :test 'equal)))
          (with-temp-file my/vulpea-aggregate-todo-file
            (insert "#+TITLE: Aggregated Desktop TODOs\n"
                    "# Auto-generated. Do not edit manually.\n"
                    (format "# Last updated: %s\n\n"
                            (format-time-string "%Y-%m-%d %a %H:%M")))
            (dolist (note notes)
              (let ((file (vulpea-note-path note)))
                (unless (gethash file seen)
                  (puthash file t seen)
                  (let ((title (vulpea-note-title note))
                        (todos (my/vulpea--extract-todos file)))
                    (when todos
                      (insert (format "* [[file:%s][%s]]\n" file title))
                      (dolist (todo todos)
                        (let* ((kw      (plist-get todo :keyword))
                               (heading (plist-get todo :title))
                               (tags    (plist-get todo :tags))
                               (plan    (plist-get todo :plan))
                               (props   (plist-get todo :props))
                               (tag-str (if tags
                                            (format " :%s:" (string-join tags ":"))
                                          "")))
                          (insert (format "** %s %s%s\n" kw heading tag-str))
                          (when plan  (insert "   " plan  "\n"))
                          (when props (insert props "\n"))))))))))
          (setq my/vulpea-aggregate-dirty nil)
          (message "vulpea-aggregate: wrote %s" my/vulpea-aggregate-todo-file))
      (error (message "vulpea-aggregate: %s" (error-message-string err)))))))

(defun my/vulpea-aggregate-setup (&rest _)
  "Start the aggregation timer and register hooks, if the output file is configured."
  (when my/vulpea-aggregate-todo-file
    (add-hook 'my/vulpea-todo-update-hook
              (lambda () (setq my/vulpea-aggregate-dirty t)))
    (add-hook 'org-mode-hook
              (lambda ()
                (add-hook 'after-save-hook
                          (lambda ()
                            (when (and (org-automate-buffer-p)
                                       (let ((tags (vulpea-buffer-tags-get t)))
                                         (and (member "todo" tags)
                                              (not (member my/vulpea-aggregate-exclude-tag tags)))))
                              (setq my/vulpea-aggregate-dirty t)))
                          nil
                          t
                          )))
    (run-with-idle-timer 10 nil #'my/vulpea-aggregate-todos)
    (when my/vulpea-aggregate-timer (cancel-timer my/vulpea-aggregate-timer))
    (setq my/vulpea-aggregate-timer
          (run-with-timer 3600 3600 #'my/vulpea-aggregate-todos))
    (add-hook 'kill-emacs-hook #'my/vulpea-aggregate-todos)))

; Opt in from config.local.el:
;   (setq my/vulpea-aggregate-todo-file "/path/to/todos.org")
;   (add-hook 'emacs-startup-hook #'my/vulpea-aggregate-setup)
;
; Alternate initialization using my vulpea module modifications:
;   (setq my/vulpea-aggregate-todo-file "/path/to/todos.org")
;   (after! vulpea
;     (advice-add #'+vulpea-try-init-db-a :after #'my/vulpea-aggregate-setup))

(after! (laas org)
  (advice-add #'laas-org-mathp :override #'my/org-mathp))

(after! ox
  (defun +org-export-replace-zwsp-with-placeholder (backend)
    (unless (org-export-derived-backend-p backend 'org 'html 'latex)
      (goto-char (point-min))
      (while (re-search-forward "\\\\zwsp\\([^a-zA-Z0-9]\\|\\'\\)" nil t)
        (replace-match "\\\\zwspinternal\\1" t))))

  (add-to-list 'org-export-before-parsing-functions #'+org-export-replace-zwsp-with-placeholder t)

  ;; Based on the filter code out in the wild, but modified by Claude.
  (defun +org-export-remove-zero-width-space (text backend _info)
    "Strip incidental zero-width spaces in TEXT.
The placeholder (as emitted by the zwspinternal entity, on backends
where it expands to it) collapses to a single literal zero-width space; a lone
zero-width space is removed. The org backend is left untouched."
    (unless (org-export-derived-backend-p backend 'org)
      (let* ((text (replace-regexp-in-string "\u200B" "" text)))
        (replace-regexp-in-string my-org-zwsp-placeholder "\u200B" text))))

  (add-to-list 'org-export-filter-final-output-functions #'+org-export-remove-zero-width-space t)
  )

(defvar my-lazy-initialize-org-latex-preview-autoloads nil)
(after! org
  (defun my-initialize-org-latex-preview-autoloads ()
    ;; Copied from org-latex-preview
    (setq org-latex-preview--dvisvgm3-minor-version
          (or (and (executable-find "dvisvgm")
                   (let ((default-directory "~"))
                     (with-temp-buffer
                       (call-process "dvisvgm" nil t nil "--version")
                       (let ((ver (version-to-list
                                   (string-trim (buffer-string) "dvisvgm "))))
                         (and (= (car ver) 3) (cadr ver))))))
              -1))
    (setq org-latex-preview-process-alist
          `((dvipng
             :programs ("latex" "dvipng")
             :description "dvi > png"
             :message "you need to install the programs: latex and dvipng."
             :image-input-type "dvi"
             :image-output-type "png"
             :latex-compiler ("%l -interaction nonstopmode -output-directory %o %f")
             :image-converter ("dvipng --follow -D %D -T tight --depth --height -o %B-%%09d.png %f")
             :transparent-image-converter
             ("dvipng --follow -D %D -T tight -bg Transparent --depth --height -o %B-%%09d.png %f"))
            (dvisvgm
             :programs ("latex" "dvisvgm")
             :description "dvi > svg"
             :message "you need to install the programs: latex and dvisvgm."
             :image-input-type "dvi"
             :image-output-type "svg"
             :latex-compiler ("%l -interaction nonstopmode -output-directory %o %f")
             ;; The --optimise, --clipjoin, and --relative flags cause dvisvgm to
             ;; do some extra work to tidy up the SVG output, but barely add to
             ;; the overall dvisvgm runtime (<1% increace, from testing).
             :image-converter
             ,(list (concat "dvisvgm --page=1- --optimize --clipjoin --relative --no-fonts"
                            (if (>= org-latex-preview--dvisvgm3-minor-version 2)
                                " -v3 --message='processing page {?pageno}: output written to {?svgpath}'" "")
                            " --bbox=preview -o %B-%%9p.svg %f")))
            (imagemagick
             :programs ("pdflatex" "convert")
             :description "pdf > png"
             :message "you need to install the programs: latex and imagemagick."
             :image-input-type "pdf"
             :image-output-type "png"
             :latex-compiler ("pdflatex -interaction nonstopmode -output-directory %o %f")
             :image-converter
             ("convert -density %D -trim -antialias %f -quality 100 %B-%%09d.png")))
          ))
  (unless my-lazy-initialize-org-latex-preview-autoloads
    (my-initialize-org-latex-preview-autoloads)
    )

  ;; An issue when loading org-mode;
  ;; local vars don't seem to get read until after latex preview
  ;; has been started, if STARTUP has specified so.
  ;; Unfortunately, that means disabling precompile
  ;; doesn't get applied in time to quiet the warning.
  ;; In that situation, we will forcefully apply local vars.
  (defun my-org-latex-preview--apply-local-vars (&rest args)
    (when org-mode-loading
      (hack-local-variables)
      ))
  (advice-add 'org-latex-preview :before #'my-org-latex-preview--apply-local-vars)

  (use-package! org-latex-preview
    :if (executable-find "latex")
    ;; Turn on `org-latex-preview-mode', it's built into Org and much faster/more
    ;; featured than org-fragtog. (Remember to turn off/uninstall org-fragtog.)
    :hook (org-mode . org-latex-preview-mode)
    :init

    ;; The function org-latex-preview is an autoload, so we can set the
    ;; keybindings before loading the package.

    (defun my/org-latex-preview-all (&optional arg)
      (interactive "P")
      (org-latex-preview (my/shift-prefix arg 2)))

    (map! :localleader :mode org-mode
          (:desc "Insert Zero-width space" "SPC" (cmd! (insert #x200B)))
          :prefix ("z" . "previews/misc")
          :desc "Preview latex" "l" #'org-latex-preview
          :desc "Preview all latex" "L" #'my/org-latex-preview-all
          )

    :config
    ;; Increase preview width
    (plist-put org-latex-preview-appearance-options
               :page-width nil)
    ; Not sure if this is true for all machines,
    ; but in the environments I have tried this on, the scale is too big.
    ; It no longer seems to have effect on those machines, but leaving the preference.
    (plist-put org-latex-preview-appearance-options
               :scale 0.5)
    ; zoom, on the other hand, seems too small on some machines but not others.
    ;(plist-put org-latex-preview-appearance-options
    ;           :zoom 1.25)

    ;; ;; Use dvisvgm to generate previews
    ;; ;; You don't need this, it's the default:
    (setq org-latex-preview-process-default 'dvisvgm)

    ;; ;; Block C-n, C-p etc from opening up previews when using `org-latex-preview-mode'
    ;; (setq org-latex-preview-mode-ignored-commands
    ;;       '(next-line previous-line mwheel-scroll
    ;;         scroll-up-command scroll-down-command))

    ;; ;; Enable consistent equation numbering
    ;; (setq org-latex-preview-numbered t)

    ;; Bonus: Turn on live previews.  This shows you a live preview of a LaTeX
    ;; fragment and updates the preview in real-time as you edit it.
    ;; To preview only environments, set it to '(block edit-special) instead
    (setq org-latex-preview-mode-display-live t)

    ;; More immediate live-previews -- the default delay is 1 second
    (setq org-latex-preview-mode-update-delay 0.25)
    ))

(when (featurep :system 'windows)
  ;; On WSL with virtiofs enabled, precompilation hangs
  ;; because scanning the Windows TEMP dir for TEXINPUTS is extremely slow.
  ;;
  ;; A coarser possible implementation would be to
  ;; just set temporary-file-directory locally on the
  ;; org-latex-preview-mode-hook
  (defun my-org-latex-preview-setup-wsl-crossover (distro)
    (defconst my-wsl-temporary-file-directory (concat "//wsl.localhost/" distro "/tmp/"))

    (setq my-lazy-initialize-org-latex-preview-autoloads t)
    (defvar my-org-latex-preview--autoloads-initialized nil)

    ;; Created by Google.
    (defun current-dir-complex-p (&optional threshold dir)
      "Return non-nil if DIR (default `default-directory') has more than THRESHOLD folders.
THRESHOLD defaults to 50."
      (let ((limit (or threshold 50))
            (target (or dir default-directory))
            (count 0))
        (catch 'exceeded
          (dolist (entry (directory-files-and-attributes
                          target nil directory-files-no-dot-files-regexp t))
            ;; (nth 1 entry) is t for directories, a string for symlinks, nil for files
            (when (eq (nth 1 entry) t)
              (setq count (1+ count))
              (when (> count limit)
                (throw 'exceeded t))))
          nil)))


    (defun my-org-latex-preview--redirect-temp (orig-fn &rest args)
      (let ((temporary-file-directory my-wsl-temporary-file-directory))
        ;; Safety - make sure WSL is running so we don't hang.
        ;; I believe, but am not sure, that all current
        ;; users of this are always part of a current compilation.
        (file-exists-p temporary-file-directory)
        (apply orig-fn args)
      ))

    ;; While things generally work with latex given my precompilation advice below,
    ;; lualatex apparently is trying (via kpathsea) to scan the entire *output* directory structure -
    ;; which in this case is the massive Windows Temp dir. It easily times out org-latex-preview.
    ;; The easiest reasonable approach would be a subdirectory for temporary-file-directory,
    ;; which I have commented out below.
    ;; But the most satisfying approach, albeit requiring maintenance
    ;; when org-latex-preview internals change, is to have org-latex-preview
    ;; use the WSL temp *everywhere*.
    (advice-add 'org-latex-preview--tex-compile-async :around #'my-org-latex-preview--redirect-temp)
    (advice-add 'org-latex-preview--image-extract-async :around #'my-org-latex-preview--redirect-temp)
    (advice-add 'org-latex-preview--do-cleanup :around #'my-org-latex-preview--redirect-temp)
    (advice-add 'org-latex-preview--generic-callback :around #'my-org-latex-preview--redirect-temp)
    (advice-add 'org-latex-preview--dvipng-filter :around #'my-org-latex-preview--redirect-temp)

    ;;(add-hook! 'org-latex-preview-mode-hook
    ;;  (setq-local temporary-file-directory (concat "//wsl.localhost/" distro "/tmp/")))

    (advice-add 'org-latex-preview--create-image-async :before
                (defun my-org-latex-preview--lazy-initialize-autoloads (&rest _)
                  (unless my-org-latex-preview--autoloads-initialized
                    (my-initialize-org-latex-preview-autoloads)
                    (setq my-org-latex-preview--autoloads-initialized t)
                    (advice-remove 'org-latex-preview--create-image-async #'my-org-latex-preview--lazy-initialize-autoloads)
                    ))
                )

    (advice-add 'org-latex--precompile :around
                (defun my-org-latex--precompile (orig-fn info preamble &optional tempfile-p spec)
                  (defvar-local my-org-latex-preview--precompile-safe nil)

                  (when-let* ((temporary-file-directory my-wsl-temporary-file-directory)
                              ;; This seems to be enough to start WSL if it is not already running,
                              ;; rather than continuing to precompile and hanging as
                              ;; sometimes seems to happen.
                              (_ (or
                                  my-org-latex-preview--precompile-safe
                                  (file-exists-p temporary-file-directory)))
                              (_ (or
                                  my-org-latex-preview--precompile-safe
                                  tempfile-p
                                  (string-prefix-p "//wsl" default-directory)
                                  (not (current-dir-complex-p default-directory)))))
                    (setq my-org-latex-preview--precompile-safe t)
                    (funcall orig-fn info preamble tempfile-p spec)
                    )))))


;; Created by Claude.
;; Fixes issue with completion of section links not working.
;;
;; Upstream `pcomplete/org-mode/searchhead' (used for [[* link completion, by
;; both C-M-i and corfu) searches with the unanchored `org-outline-regexp', so
;; it also matches mid-line text like "*bold* text".  Before the first heading
;; that errors with (wrong-type-argument arrayp nil), and empty headings error
;; with args-out-of-range.  Only match real headings and skip empty ones.
(after! org-pcomplete
  (defun pcomplete/org-mode/searchhead ()
    "Complete against all headings."
    (while (pcomplete-here
            (save-excursion
              (goto-char (point-min))
              (let (tbl)
                (while (re-search-forward org-outline-regexp-bol nil t)
                  (let ((s (org-link-heading-search-string)))
                    (when (> (length s) 1)
                      (push (substring s 1) tbl))))
                (pcomplete-uniquify-list tbl)))))))

;; Created by Claude.
;; A command for inserting links to headings.
;; Was a bit unsolicited, but probably will be useful.
(after! org
  (defun my/org-insert-heading-link ()
    "Pick a heading in this buffer and insert a [[*Heading]] link to it."
    (interactive)
    (let (headings)
      (org-with-wide-buffer
       (goto-char (point-min))
       (while (re-search-forward org-heading-regexp nil t)
         (let ((s (org-link-heading-search-string)))
           (when (> (length s) 1)
             (push (substring-no-properties s 1) headings)))))
      (let ((h (completing-read "Heading: " (delete-dups (nreverse headings)) nil t)))
        (insert (org-link-make-string (concat "*" h)))))))
