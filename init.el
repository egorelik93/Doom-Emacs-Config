;;; init.el -*- lexical-binding: t; -*-

;; This file controls what Doom modules are enabled and what order they load
;; in. Remember to run 'doom sync' after modifying it!

;; NOTE Press 'SPC h d h' (or 'C-h d h' for non-vim users) to access Doom's
;;      documentation. There you'll find a link to Doom's Module Index where all
;;      of our modules are listed, including what flags they support.

;; NOTE Move your cursor over a module's name (or its flags) and press 'K' (or
;;      'C-c c k' for non-vim users) to view its documentation. This works on
;;      flags as well (those symbols that start with a plus).
;;
;;      Alternatively, press 'gd' (or 'C-c c d') on a module to browse its
;;      directory (for easy access to its source code).

(defun my/trace (e)
  (print! "%S" e)
  e
  )

(defmacro my-doom-module-list! (doom-spec)
  "Take a (doom! modules) form, and extract modules as a list.

This allow +lookup/documentation to continue working."
  (list 'backquote (cdr doom-spec)))

(defconst my-benchmark-init nil)

(defconst my-enable-evil nil)
(defconst my-enable-evil-everywhere nil)
(defconst my-redirect-evil-emacs-maps t)
(defconst my-redirect-evil-maps t)
(defconst my-log-evil-keybinds nil)
(defconst my-enable-evil-like-keymap nil)
(defconst my-use-doom-default-bindings nil)
; Needed for bindings to behave as expected;
; I imagine that my setting in config.el is probably too late for insert.
; I have configured it so that if this is nil, we will ignore insert bindings.
(setq evil-disable-insert-state-bindings t)

(defvar my-modules-replace-list nil)
(defvar my-modules-local-doom nil
  "Additional modules to enable.
These come before the config modules.")
(defvar my-modules-local-user nil
  "Additional modules to enable.
These come after the config modules.")
(defvar my-modules-local-lang :keep
  "An alternative to the common case of replacing the first :lang list.
Do not use this if replacing any :lang sections manually.")
(defvar my-modules-local-tools :keep
    "An alternative to the common case of replacing the first :tools list.
Do not use this if replacing any :lang sections manually.")
(defvar my-modules-remove-lsp nil
  "If t, filter lsp and all +lsp flags")
(defvar my-modules-remove-tree-sitter nil
  "If t, filter treesitter and all +treesitter flags"
  )

(when noninteractive
  (load! "my-modules-lib" doom-user-dir)
  )

(when (and noninteractive
           (file-exists-p (concat doom-user-dir "local/modules.el")))
  (load! "modules" (concat doom-user-dir "local")))

(when (and noninteractive (not (eq my-modules-local-lang :keep)))
  (add-to-list 'my-modules-replace-list `(:lang . ,my-modules-local-lang))
  )
(when (and noninteractive (not (eq my-modules-local-tools :keep)))
  (add-to-list 'my-modules-replace-list `(:tools . ,my-modules-local-tools))
  )

(when (and noninteractive my-modules-remove-lsp)
  (add-to-list 'my-modules-replace-list 'lsp)
  (add-to-list 'my-modules-replace-list '+lsp)
  )
(when (and noninteractive my-modules-remove-tree-sitter)
  (add-to-list 'my-modules-replace-list 'tree-sitter)
  (add-to-list 'my-modules-replace-list '+tree-siiter)
  )

(defmacro my-doom! (doom)
  "This wrapper around doom! ensures that +lookup/documentation (:leader c k)
continues to function despite using a dynamic list of modules."
  (when noninteractive
    (let ((module-spec (cdr doom)))
      `(doom! (my-modules-replace my-modules-replace-list
                                  ,(list 'backquote module-spec)))
      )))

(my-doom!
(doom! :input
       ;;bidi              ; (tfel ot) thgir etirw uoy gnipleh
       ;;chinese
       ;;japanese
       ;;layout            ; auie,ctsrnm is the superior home row

       :completion
       ;;company           ; the ultimate code completion backend
       (corfu +icons +orderless +dabbrev)  ; complete with cap(f), cape and a flying feather!
       ;;helm              ; the *other* search engine for love and life
       ;;ido               ; the other *other* search engine...
       ;;ivy               ; a search engine for love and life
       vertico           ; the search engine of the future

       :ui
       ;;deft              ; notational velocity for Emacs
       doom              ; what makes DOOM look the way it does
       dashboard    ; a nifty splash screen for Emacs
       doom-quit         ; DOOM quit-message prompts when you quit Emacs
       ;;(emoji +unicode)  ; 🙂
       hl-todo           ; highlight TODO/FIXME/NOTE/DEPRECATED/HACK/REVIEW
       indent-guides     ; highlighted indent columns
       (ligatures +extra) ; ligatures and symbols to make your code pretty again
       minimap           ; show a map of the code on the side
       modeline          ; snazzy, Atom-inspired modeline, plus API
       ;;nav-flash         ; blink cursor line after big motions
       ;;neotree           ; a project drawer, like NERDTree for vim
       ophints           ; highlight the region an operation acts on
       (popup +defaults)   ; tame sudden yet inevitable temporary windows
       smooth-scroll     ; So smooth you won't believe it's not butter
       tabs              ; a tab bar for Emacs
       treemacs          ; a project drawer, like neotree but cooler
       ;;unicode           ; extended unicode support for various languages
       (vc-gutter +pretty) ; vcs diff in the fringe
       vi-tilde-fringe   ; fringe tildes to mark beyond EOB
       ;;window-select     ; visually switch windows
       workspaces        ; tab emulation, persistence & separate workspaces
       ;;zen               ; distraction-free coding or writing

       :editor
       ,@(when my-enable-evil
           (if my-enable-evil-everywhere
               '((evil +everywhere))
             '(evil)))
       ;(evil +everywhere); come to the dark side, we have cookies
       my-modal
       file-templates    ; auto-snippets for empty files
       fold              ; (nigh) universal code folding
       ;;(format +onsave)  ; automated prettiness
       ;;god               ; run Emacs commands without modifier keys
       ;;lispy             ; vim for lisp, for people who don't like vim
       multiple-cursors  ; editing in many places at once
       ;;objed             ; text object editing for the innocent
       ;;parinfer          ; turn lisp into python, sort of
       ;;rotate-text       ; cycle region at point between text candidates
       snippets          ; my elves. They type so I don't have to
       (whitespace +guess +trim)  ; a butler for your whitespace
       ;;word-wrap         ; soft wrapping with language-aware indent

       :emacs
       (dired +icons)    ; making dired pretty [functional]
       electric          ; smarter, keyword-based electric-indent
       ;;eww               ; the internet is gross
       ;;ibuffer         ; interactive buffer management
       tramp             ; remote files at your arthritic fingertips
       (undo +tree)             ; persistent, smarter undo for your inevitable mistakes
       vc                ; version-control and Emacs, sitting in a tree

       :term
       eshell            ; the elisp shell that works everywhere
       shell             ; simple shell REPL for Emacs
       ;;term              ; basic terminal emulator for Emacs
       (:unless (featurep :system 'windows) vterm)
       ;;vterm             ; almost the best terminal emulation in Emacs
       (ghostel +everywhere)           ; the best terminal emulation in Emacs

       :checkers
       syntax              ; tasing you for every semicolon you forget
       ;;(spell +flyspell) ; tasing you for misspelling mispelling
       jinx
       ;;grammar           ; tasing grammar mistake every you make

       :tools
       ;;ansible
       ;;biblio            ; Writes a PhD for you (citation needed)
       ;;collab            ; buffers with friends
       debugger          ; FIXME stepping through code, to help you add bugs
       ;;dap               ; Old version of debugger that I copied, which still uses dap mode.
       ;;direnv
       ;;docker
       ;;editorconfig      ; let someone else argue about tabs vs spaces
       ;;ein               ; tame Jupyter notebooks with emacs
       (eval +overlay)     ; run code, run (also, repls)
       ;;lookup              ; navigate your code and its documentation
       ;;llm               ; when I said you needed friends, I didn't mean...
       (lsp +lsp +booster +peek)        ; M-x vscode
       magit             ; a git porcelain for Emacs
       ;;make              ; run make tasks from Emacs
       ;;pass              ; password manager for nerds
       ;;pdf               ; pdf enhancements
       ;;terraform         ; infrastructure as code
       ;;tmux              ; an API for interacting with tmux
       tree-sitter         ; syntax and parsing, sitting in a tree...
       ;;upload            ; map local to remote projects via ssh/ftp

       ;; Me: Use this area for any tools items we want shared across all machines
       ;; Comment out in the first list.
       :tools
       lookup              ; navigate your code and its documentation

       :os
       (:if (featurep :system 'macos) macos)  ; improve compatibility with macOS
       (tty +osc)              ; improve the terminal Emacs experience

       :lang
       ;;ada               ; In strong typing we (blindly) trust
       ;;(agda +local)     ; types of types of types of types...
       ;;beancount         ; mind the GAAP
       (cc +lsp)         ; C > C++ == 1
       ;;clojure           ; java with a lisp
       ;;common-lisp       ; if you've seen one lisp, you've seen them all
       ;;coq               ; proofs-as-programs
       ;;crystal           ; ruby at the speed of c
       (csharp +lsp +tree-sitter) ; unity, .NET, and mono shenanigans
       ;;data              ; config/data formats
       ;;(dart +flutter)   ; paint ui and not much else
       ;;dhall
       ;;elixir            ; erlang done right
       ;;elm               ; care for a cup of TEA?
       ;;emacs-lisp        ; drown in parentheses
       ;;erlang            ; an elegant language for a more civilized age
       ;;ess               ; emacs speaks statistics
       ;;factor
       ;;faust             ; dsp, but you get to keep your soul
       ;;fortran           ; in FORTRAN, GOD is REAL (unless declared INTEGER)
       ;;fsharp            ; ML stands for Microsoft's Language
       ;;fstar             ; (dependent) types and (monadic) effects and Z3
       ;;gdscript          ; the language you waited for
       ;;(go +lsp)         ; the hipster dialect
       ;;(graphql +lsp)    ; Give queries a REST
       (haskell +lsp +tree-sitter)    ; a language that's lazier than I am
       ;;hy                ; readability of scheme w/ speed of python
       ;;idris             ; a language you can depend on
       ;;json              ; At least it ain't XML
       ;;janet             ; Fun fact: Janet is me!
       ;;(java +lsp)       ; the poster child for carpal tunnel syndrome
       ;;javascript        ; all(hope(abandon(ye(who(enter(here))))))
       ;;julia             ; a better, faster MATLAB
       ;;kotlin            ; a better, slicker Java(Script)
       ;;latex             ; writing papers in Emacs has never been so fun
       ;;lean              ; for folks with too much to prove
       ;;ledger            ; be audit you can be
       ;;lua               ; one-based indices? one-based indices
       (markdown +tree-sitter)          ; writing docs for people to ignore
       ;;nim               ; python + lisp at the speed of c
       ;;nix               ; I hereby declare "nix geht mehr!"
       ;;ocaml             ; an objective camel
       ;;odin              ; C, minus its footguns
       ;;(org +pretty)               ; organize your plain life in plain text
       ;;php               ; perl's insecure younger brother
       ;;plantuml          ; diagrams for confusing people more
       ;;graphviz          ; diagrams for confusing yourself even more
       ;;purescript        ; javascript, but functional
       ;;python            ; beautiful is better than ugly
       ;;qt                ; the 'cutest' gui framework ever
       ;;racket            ; a DSL for DSLs
       ;;raku              ; the artist formerly known as perl6
       ;;rest              ; Emacs as a REST client
       ;;rst               ; ReST in peace
       ;;(ruby +rails)     ; 1.step {|i| p "Ruby is #{i.even? ? 'love' : 'life'}"}
       (rust +lsp +tree-sitter)       ; Fe2O3.unwrap().unwrap().unwrap().unwrap()
       ;;scad              ; trust the preview, regret the render
       ;;scala             ; java, but good
       ;;(scheme +guile)   ; a fully conniving family of lisps
       ;;(sh +lsp)                ; she sells {ba,z,fi}sh shells on the C xor
       (sml +tree-sitter)
       ;;solidity          ; do you need a blockchain? No.
       ;;swift             ; who asked for emoji variables?
       ;;terra             ; Earth and Moon in alignment for performance.
       ;;web               ; the tubes
       ;;yaml              ; JSON, but readable
       ;;zig               ; C, but simpler

       ;; Me: Use this area for any lang items we want shared across all machines
       ;; Comment out in the first list.
       :lang
       emacs-lisp        ; drown in parentheses
       ;; We want to enable a markdown reader everywhere, but not necessarily
       ;; with tree-sitter.
       ;; But the last item seems to win, and neither do we
       ;; want to override the existing (markdown +tree-sitter) above.
       ;; So we need to leave the existing item uncommented, and guard this one.
       ;; Currently, modulep! does not work anywhere else in noninteractive mode,
       ;; due to https://github.com/doomemacs/core/issues/8884.
       ;; But because the doom! macro also populates the module cache in a loop,
       ;; this seems to work here (presumably only for earlier items).
       ;; If something goes wrong, check for updated implementations of
       ;; doom!, modulep!, and doom-module.
       (:if (not (modulep! :lang markdown)) markdown) ; writing docs for people to ignore
       (org +dragndrop +pretty)               ; organize your plain life in plain text
       (latex +cdlatex)               ; writing papers in Emacs has never been so fun
       (sh +lsp)                ; she sells {ba,z,fi}sh shells on the C xor
       (:if (featurep :system 'windows) (sh +lsp +powershell))

       :email
       ;;(mu4e +org +gmail)
       ;;notmuch
       ;;(wanderlust +gmail)

       :app
       ;;calendar
       ;;emms
       ;;everywhere        ; *leave* Emacs!? You must be joking
       ;;irc               ; how neckbeards socialize
       ;;(rss +org)        ; emacs as an RSS reader

       ,@(my-modules-get-replacement my-modules-local-doom t t)

       :config
       ;;literate
       ;(default +bindings +smartparens))
       ,@(if (or my-enable-evil my-use-doom-default-bindings)
            '((default +bindings +smartparens))
          '(
            (default +smartparens)
            default-bindings
            ))

       :editor
       (aas +laas)

       :lang
       ;;org-pretty          ; stop org fontifying markup inside code/verbatim

       ;; Potentially useful modules to enable here:
       ;;
       ;; :tools
       ;; vulpea
       ;; my-agent-shell
       ;;
       ;; :email
       ;; my-gnus
       ;;
       ,@(my-modules-get-replacement my-modules-local-user t t)
       ))

;; If you're a dark-mode user who suffers from the "flash of white Emacs" when
;; you first open Emacs, uncomment this (and adjust the color as you like).
;; (add-to-list 'initial-frame-alist '(background-color . "#000000"))


(defun my-set-org-latex-preview-dvisvgm3-minor-version (minor-version)
  "IMPORTANT FOR Windows-to-WSL crossover!

Org-latex-preview--dvisvgm3-minor-version is an autoloaded variable in org-latex-preview,
which tries to run dvisvgm and get its version to initialize itself.
Being autoloaded, this means it runs at emacs startup, even when org is not being used.
Unfortunately, this means that with the WSL crossover, the forwarding dvisvgm script
gets called and spins up WSL if not already started.

All we can do to suppress this autoload is set the minor version *here*,
for doom sync to pick up.
On my machines, it should be safe enough to set this to a recent version.
The actual value is determined when org loads or org-latex-preview is used,
depending on whether my-org-latex-preview-setup-wsl-crossover was called.
If the value here is not appropriate, set this manually in local/init.el.
"
  (setq org-latex-preview--dvisvgm3-minor-version minor-version)
  )
(my-set-org-latex-preview-dvisvgm3-minor-version 6)


(when my-log-evil-keybinds
  (setq message-log-max (* message-log-max 10))
  )

;; Set native-comp-async-env-modifier-form to this in scopes
;; we want to async compile doom-dependent files.
(setq my-native-comp-async-env-modifier-form `(progn
  (require 'doom)
  (require 'doom-modules)
  (let ((dir (doom-module-locate-path '(:doom . compat))))
    (load! "+use-package" dir)
    (load! "+keybinds" dir))
  (defvar doom-disabled-packages ',doom-disabled-packages)
  (load! "redirect-evil-to-boon" ,doom-user-dir)
  ))

(when (or my-redirect-evil-emacs-maps my-redirect-evil-maps)
  (add-hook
   'doom-before-modules-init-hook
   (defun my-redirect-evil-maps ()
     (load! "redirect-evil-to-boon" doom-user-dir)
     )))


(when my-benchmark-init
  (add-hook! 'doom-before-modules-init-hook (benchmark-init/activate))
)


;; A new optimization in Emacs 31, seems to shave of varying amounts of
;; load time.
(when (boundp 'load-path-filter-function)
  (setq load-path-filter-function #'load-path-filter-cache-directory-files))


;; Since we involve el-patch during doom sync,
;; set this here.
(setq el-patch-enable-use-package-integration nil)


;; Replaces my/base-factor-[width/height].
;; Must be set in local/init.el.
;; Using these instead eliminates flicker.
(defvar my/frame-width-base-factor nil
  "Percentage of screen to set default frame width to, e.g. 0.30")
(defvar my/frame-height-base-factor nil
  "Percentage of screen to set default frame height to, e.g. 0.35")

;; Ultimately descended from https://www.reddit.com/r/emacs/comments/9c0a4d/tip_setting_initial_frame_size_and_position/
(defun my/default-frame-dims (base-factor-width base-factor-height)
  (let* (
         (a-width (* (x-display-pixel-width) base-factor-width))
         (a-height (* (x-display-pixel-height) base-factor-height))
         (a-left (truncate (/ (- (x-display-pixel-width) a-width) 2)))
         (a-top (truncate (/ (- (x-display-pixel-height) a-height) 2))))
    `(
      (left . ,(truncate a-left))
      (top . ,(truncate a-top))
      (width . (text-pixels . ,(truncate a-width)))
      (height . (text-pixels . ,(truncate a-height))))))

(defun my/early-setup-frame-dims ()
  (when (and my/frame-width-base-factor my/frame-height-base-factor)
    (condition-case nil
        (setq default-frame-alist
            (append
             default-frame-alist
             (my/default-frame-dims my/frame-width-base-factor my/frame-height-base-factor)))
      ;; `x-display-pixel-width' seems to fail in exactly one situation -
      ;; when running in daemon mode in WSL; something about WSLg tricks
      ;; emacs into running code that fails.
      ;; `window-system-initialization' seems to be the function that connects to the display.
      ;; Given the narrow case, it probably does not make sense to optimize for it,
      ;; instead treating it as a fallback we do not want running normally.
      ;; For that reason, we intentionally avoid using any macros here.
      (error (advice-add
              #'window-system-initialization :after
              (defun my/fallback-setup-frame-dims (&rest _)
                (let ((p (assq window-system window-system-default-frame-alist))
                      (dims (my/default-frame-dims my/frame-width-base-factor my/frame-height-base-factor)))
                  (if p
                      (setcdr p (append (cdr p) dims))
                    (setq window-system-default-frame-alist
                          (cons (cons window-system dims) window-system-default-frame-alist)))))))
               )))

(unless noninteractive
  (add-hook 'before-init-hook #'my/early-setup-frame-dims))




; Must be at end of file
;
(when (file-exists-p (concat doom-user-dir "local/init.el"))
  (load! "init" (concat doom-user-dir "local")))
