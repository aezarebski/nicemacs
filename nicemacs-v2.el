;;; -*- lexical-binding: t; -*-
;; [[file:nicemacs-v2.org::*Preamble][Preamble:1]]
;;; Nicemacs.v2 -*- lexical-binding: t -*-
;;; ==================================================================
;;                 _
;;          ____  (_)_______  ____ ___  ____ ___________
;;         / __ \/ / ___/ _ \/ __ `__ \/ __ `/ ___/ ___/
;;        / / / / / /__/  __/ / / / / / /_/ / /__(__  )
;;       /_/ /_/_/\___/\___/_/ /_/ /_/\__,_/\___/____/
;;
;; To update your packages carry out the following steps:
;;
;; 1. M-x list-packages
;; 2. Press `r' to refresh
;; 3. Press `U' to mark upgradable packages
;; 4. Press `x' to execute the upgrades
;;
;;
;;  Maybe just: don't neglect the Elisp manual.  I've read it _far_
;;  more than the regular Emacs manual, and it's surprisingly fun.
;;  Seeing Emacs as an interactive lisp machine to be programmed
;;  rather than an editor to be configured makes many things easier.
;;
;;  ~ Tim Vaughan (2023)
;;
;; The main alternative [to RStudio] is Emacs Speaks Statistics...
;;
;;  ~ Hadley Wickham, R Packages (removed in the 2nd edition).
;;
;; Packages used
;; -------------
;;
;; - `cl-lib'
;; - `copilot'
;; - `dired'
;; - `editorconfig' EditorConfig Emacs Plugin
;; - `ess' Emacs Speaks Statistics
;; - `evil' Extensible Vi layer for Emacs.
;; - `evil-collection' A set of keybindings for Evil mode
;; - `evil-mc'
;; - `evil-mc-extras' Extra functionality for evil-mc
;; - `evil-surround'
;; - `exec-path-from-shell' environment variable management.
;; - `f' API for files and directories
;; - `flyspell'
;; - `hl-todo' Highlight TODO and similar keywords
;; - `htmlize' Convert buffer text and decorations to HTML.
;; - `ligature' Ligature support for Emacs.
;; - `lorem-ipsum' Insert dummy pseudo Latin text
;; - `magit' A Git porcelain inside Emacs.
;; - `markdown-mode' Major mode for Markdown-formatted text
;; - `multiple-cursors' Multiple cursors for Emacs.
;; - `pyvenv' Python virtual environment interface
;; - `quarto-mode' A (poly)mode for https://quarto.org
;; - `rainbow-mode' Colorize color names in buffers
;; - `realgud' A front-end for interacting debuggers
;; - `s' The long lost Emacs string manipulation library.
;; - `unfill' Do the opposite of fill-paragraph or fill-region
;; - `which-key' Display available keybindings in popup
;; - `writegood-mode' Polish up poor writing on the fly
;; - `yasnippet' Yet another snippet extension for Emacs
;; - `yasnippet-snippets' Collection of yasnippet snippets
;;
;;; ==================================================================
;; Preamble:1 ends here

;; [[file:nicemacs-v2.org::*STUFF 1][STUFF 1:1]]
(require 'package)
(setq package-install-upgrade-built-in t)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(setq load-prefer-newer t)

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

(eval-when-compile
  (require 'use-package))
(require 'bind-key)

(setq user-full-name "Alexander E. Zarebski")

(defvar nice-journal-directory "~/Documents/journal/"
  "The directory for nicemacs journal files.")
(defvar nice-notes-directory "~/public-site/org/notes"
  "The directory for nicemacs notes files.")
(defvar nice-website-directory "~/aezarebski.github.io/"
  "The directory for my website.")
(defvar nice-nicemacs-directory "~/Documents/nicemacs"
  "The path to the nicemacs directory on this machine.")
(defvar nice-resources-dir (expand-file-name "resources" nice-nicemacs-directory)
  "The path to the nicemacs resources directory on this machine.")
(defvar nice-snippet-directory "~/.emacs.d/snippets"
  "The path to the whipper snipper directory on this machine.")

(use-package cl-lib
  :ensure t)
;; STUFF 1:1 ends here

;; [[file:nicemacs-v2.org::*CSV][CSV:1]]
;; CSV
;; ---
;;
;; + C-c C-a - will align the columns
;; + C-c C-u - will un-align the columns
;;
;; NOTE that the `rainbow-csv` package needs to be downloaded from
;; GitHub. The `:ensure t` won't work for this package.
(use-package csv-mode
  :ensure t
  :mode (("\\.csv\\'" . csv-mode)
         ("\\.tsv\\'" . csv-mode))
  :hook (csv-mode . rainbow-csv-mode))

(use-package rainbow-csv
  :load-path "~/.emacs.d/rainbow-csv/"
  :after csv-mode)
;; CSV:1 ends here

;; [[file:nicemacs-v2.org::*Evil][Evil:1]]
;; Be evil
;; =======
;;
;; Evil surroundings
;; -----------------
;;
;; 1. Enter visual mode and select the text as the region.
;; 2. Press `S'.
;; 3. Type the symbol to surround it (note, if it is part of a opening
;;    and closing pair, the opening includes a space and the closing
;;    does not.)
;;
;; Evil state
;; -----------
;;
;; `C-z' toggles between emacs state and evil state. Some situations
;; clash with evil keybindings, so being able to toggle between
;; vanilla emacs and evil is useful.
;;
;; Evil search
;; -----------
;;
;; Use the `evil-search' module which is closer to vim search and set
;; incremental to `nil' so the cursor doesn't immediately jump around
;; while typing the query. The highlights will appear after you run
;; the search. You can navigate forward and backward through the
;; matches with `n' and `N'. You can use the up-and-down arrows to
;; move through previous searches.

(setq evil-want-keybinding nil)

(use-package evil
  :ensure t
  :init
  (setq evil-default-cursor 'box
        evil-normal-state-cursor 'box
        evil-insert-state-cursor 'bar
        evil-visual-state-cursor 'hollow
        evil-replace-state-cursor 'hbar
        evil-motion-state-cursor 'box
        evil-emacs-state-cursor 'box)
  :config
  (evil-mode 1)
  (evil-set-initial-state 'comint-mode 'emacs)
  (evil-set-initial-state 'agent-shell-mode 'normal)
  (evil-set-initial-state 'inferior-ess-mode 'emacs)
  (evil-set-initial-state 'inferior-ess-r-mode 'emacs)
  (evil-set-initial-state 'inferior-python-mode 'emacs))

(use-package evil-surround
  :ensure t
  :after evil
  :config
  (global-evil-surround-mode 1))

(use-package general
  :ensure t
  :demand t
  :config
  (general-evil-setup t)

  ;; Global commands: SPC ...
  (general-create-definer nice-leader
    :states '(normal visual motion)
    :keymaps 'override
    :prefix "SPC")

  ;; Mode-specific commands: SPC m ...
  (general-create-definer nice-local-leader
    :states '(normal visual motion)
    :prefix "SPC m")

  (nice-leader
   "SPC" #'execute-extended-command))

(use-package evil-collection
  :ensure t
  :after evil
  :config
  (evil-collection-init))


;; Regular Expression Builder
;; --------------------------
;;
;; NOTE that `+' doesn't work in the replacement function, you need to
;; use `\{1,\}' instead.
;;
;; Set the `re-build' syntax to `string' to avoid needing double
;; backslashes.
(require 're-builder)
(setq reb-re-syntax 'string)

(with-eval-after-load 're-builder
  (general-define-key
   :states '(normal visual motion)
   :keymaps 'reb-mode-map
   :prefix "SPC"
   "m q" #'reb-quit
   "m n" #'reb-next-match
   "m p" #'reb-prev-match))

;; alias `query-replace-regexp' to `nice-find-replace-regexp' and bind
;; it to `SPC s g x' for easy access.
;;
;; NOTE you can use C-y to paste a copied string into the query.
;;
(defalias 'nice-find-replace-regexp #'query-replace-regexp)
(nice-leader "s g x" 'nice-find-replace-regexp)
;; Evil:1 ends here

;; [[file:nicemacs-v2.org::*Fonts][Fonts:1]]
;; Fonts
;; =====
;;
;; GUI installation (easiest)
;; --------------------------
;;
;; 1. Install font-manager (the GNOME desktop font manager).
;; 2. Install from the fonts curated by Google.
;;
;; Manual installation
;; -------------------
;;
;; To install JetBrains Mono, or any other font, follow these steps:
;;
;; 1. Download and extract the font, you should have a "ttf" directory
;;    containing the font files.
;; 2. Create a font directory if you don't already have one
;;    $ mkdir -p ~/.local/share/fonts
;; 3. Copy the font files to the font directory:
;;    $ cp path/to/extracted/ttf/*.ttf ~/.local/share/fonts
;; 4. Update the font cache:
;;    $ fc-cache -f -v
;;
(use-package ligature
  :ensure t
  :config
  (ligature-set-ligatures 'prog-mode '("|>" "<-" "<<-" "==" "!=" ">=" "<="))
  (global-ligature-mode nil))


(defvar nice-font-list '("JetBrains Mono" "TeX Gyre Pagella" "Noto Sans")
  "List of fonts to cycle through.")

(defvar nice-current-font-index 0
  "Index of the current font in `nice-font-list`.")

(defun nice-apply-current-font ()
  "Set the font based on `nice-current-font-index`."
  (let ((font (nth nice-current-font-index nice-font-list)))
    (set-frame-font font t t)
    (message "Switched to font: %s" font)))

(defun nice-toggle-font ()
  "Cycle through fonts in `nice-font-list`."
  (interactive)
  (setq nice-current-font-index
        (mod (1+ nice-current-font-index) (length nice-font-list)))
  (nice-apply-current-font))

(defun nice-toggle-ligatures ()
  "Toggle ligatures on and off."
  (interactive)
  (if (bound-and-true-p global-ligature-mode)
      (global-ligature-mode -1)
    (global-ligature-mode 1)))

(defun nice-toggle-menu-bar ()
  "Toggle the visibility of the menu bar."
  (interactive)
  (if menu-bar-mode
          (menu-bar-mode -1)
        (menu-bar-mode 1)))

(nice-leader
  "t F" 'toggle-frame-fullscreen
  "t m" 'nice-toggle-menu-bar
  "t w" 'nice-toggle-font
  "t a" 'nice-toggle-ligatures
  "t l" 'toggle-truncate-lines)        ;; toggle how lines are
                                       ;; displayed.
;; Fonts:1 ends here

;; [[file:nicemacs-v2.org::*General][General:1]]
;; Look stunning
;; -------------
;;
;; `pixel-scroll-precision-mode' means you can have smooth scrolling
;; if you have a compatible mouse.
;;

(pixel-scroll-precision-mode 1)
(setq pixel-dead-time 0)

(defun nice-page-up ()
  "Scroll up by one page with smooth interpolation when available."
  (interactive)
  (if (fboundp 'pixel-scroll-interpolate-up)
      (pixel-scroll-interpolate-up)
    (scroll-down-command)))

(defun nice-page-down ()
  "Scroll down by one page with smooth interpolation when available."
  (interactive)
  (if (fboundp 'pixel-scroll-interpolate-down)
      (pixel-scroll-interpolate-down)
    (scroll-up-command)))


(setq scroll-margin 1)
;; (setq scroll-conservatively 101)
;; (setq scroll-preserve-screen-position 1)

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(setq-default scroll-bar-width 10)
(setq-default left-fringe-width 10)
(setq-default right-fringe-width 10)

;; I dislike trailing whitespace creeping into my files so the
;; following will make it visible and automatically remove it upon
;; saving. NOTE setting `show-trailing-whitespace' globally leads to
;; some things being highlighted in other buffers such as `calendar'
;; where they should not be hightlight. Doing it with
;; `nice-show-trailing-whitespace' ensures it is set locally as
;; appropriate.
(defun nice-show-trailing-whitespace ()
  "Enable trailing whitespace highlighting only when editing a file."
  (setq show-trailing-whitespace (buffer-file-name)))
(add-hook 'find-file-hook 'nice-show-trailing-whitespace)
(add-hook 'before-save-hook 'delete-trailing-whitespace)

(use-package hl-todo
  :ensure t
  :config
  (global-hl-todo-mode)
  (global-hl-line-mode t))

(defun boxed-face (colour &optional background line-width)
  "Create a face with a specified foreground COLOUR and optional BACKGROUND.

   If LINE-WIDTH is not specified, it defaults to 1.
   This face will be bold and boxed with the same colour as the foreground."
  (let ((width (or line-width 1)))
    `((t (:foreground ,colour
          :weight bold
          :background ,background
          :box (:line-width ,width
                :color ,colour))))))

(setq hl-todo-keyword-faces
      `(("TODO"   . ,(boxed-face "red" "#ffc8c8"))
        ("FIXME"  . ,(boxed-face "magenta"))
        ("NOTE"   . ,(boxed-face "cyan"))
        ("DONE"   . ,(boxed-face "blue" "#E6ECFF"))))

(setq fill-column 70)

(defun nice-toggle-fill-column-indicator ()
  "Toggle display of the fill column indicator.

When active, the indicator is set to a vertical line. It also
turns on `display-fill-column-indicator-mode' if it's not already
active, and turns it off if it is."
  (interactive)
  (display-fill-column-indicator-mode 'toggle)
  (when display-fill-column-indicator-mode
    (setq display-fill-column-indicator-character ?\u2502)
    (set-face-attribute 'fill-column-indicator nil
                        :foreground "magenta"
                        :weight 'bold)))

(nice-leader
  "p u" 'nice-page-up
  "p d" 'nice-page-down
  "t f" 'nice-toggle-fill-column-indicator)
;; General:1 ends here

;; [[file:nicemacs-v2.org::*Theme: Leuven][Theme: Leuven:1]]
(defvar nice-theme-list '(leuven leuven-dark organic-green)
  "List of themes to cycle through.")

(defvar nice-current-theme-index 0
  "Index of the current theme in `nice-theme-list`.")

(defun nice-apply-current-theme ()
  "Disable current theme and load the one at `nice-current-theme-index`."
  (mapc #'disable-theme custom-enabled-themes)
  (let ((theme (nth nice-current-theme-index nice-theme-list)))
    (load-theme theme t)
    (message "Switched to theme: %s" theme)))
;; Theme: Leuven:1 ends here

;; [[file:nicemacs-v2.org::*Font and theme combos][Font and theme combos:1]]
(defvar nice-theme-and-font-combos
  '((:key "1"
     :name "Day (Leuven + JetBrains Mono"
     :theme leuven
     :font  "JetBrains Mono")
    (:key "2"
     :name "Green (organic-green + JetBrains Mono)"
     :theme organic-green
     :font "JetBrains Mono")
    (:key "3"
     :name "Dark (modus-vivendi-tinted + JetBrains Mono"
     :theme modus-vivendi-tinted
     :font  "JetBrains Mono")
    (:key "4"
     :name "Day (solarized-light + JetBrains Mono"
     :theme solarized-light-high-contrast
     :font  "JetBrains Mono")
    (:key "5"
     :name "Day (solarized-light + Inclusive"
     :theme solarized-light-high-contrast
     :font  "Inclusive Sans")
    (:key "6"
     :name "Night (solarized-dark + Inclusive"
     :theme solarized-dark-high-contrast
     :font  "Inclusive Sans")
    (:key "7"
     :name "Default (Emacs + JetBrains Mono)"
     :theme nil
     :font "JetBrains Mono"))
  "Ordered list of theme+font preset combinations")

(defun nice--apply-theme (theme)
  "Disable current themes, then load THEME if non-nil."
  (mapc #'disable-theme custom-enabled-themes)
  (when theme
    (load-theme theme t)))

(defun nice--apply-font (font)
  "Set frame FONT for all frames and future ones."
  (set-frame-font font t t))

(defun nice-apply-theme-font-preset (preset)
  "Apply the theme+font PRESET from `nice-theme-and-font-combos'."
  (let* ((theme (plist-get preset :theme))
         (font  (plist-get preset :font))
         (name  (plist-get preset :name)))
    (nice--apply-theme theme)
    (nice--apply-font font)
    (message "Applied: %s (theme: %s, font: %s)" name theme font)))

(dolist (preset nice-theme-and-font-combos)
  (let* ((key (plist-get preset :key))
         (name (plist-get preset :name))
         (fname (intern (format "nice-apply-theme-font-%s" key))))
    (when key
      (defalias fname
        `(lambda () (interactive)
           (nice-apply-theme-font-preset ',preset)))
      (nice-leader (concat "t t " key) fname)
      (which-key-add-key-based-replacements (concat "SPC t t " key)
        (format "Theme+Font: %s" name)))))

(nice-leader
  "t t 1" #'nice-apply-theme-font-1
  "t t 2" #'nice-apply-theme-font-2
  "t t 3" #'nice-apply-theme-font-3
  "t t 4" #'nice-apply-theme-font-4
  "t t 5" #'nice-apply-theme-font-5
  "t t 6" #'nice-apply-theme-font-6
  "t t 7" #'nice-apply-theme-font-7)

;; Font and theme combos:1 ends here

;; [[file:nicemacs-v2.org::*Other][Other:1]]
;; Rainbow-mode will highlight strings indicating colours,
;; e.g. hexcodes in their corresponding colour.
(use-package rainbow-mode
  :ensure t
  :hook ((emacs-lisp-mode . rainbow-mode)
         (plantuml-mode . rainbow-mode)
         (ess-mode . rainbow-mode)))

(setq inhibit-splash-screen t)
;; Other:1 ends here

;; [[file:nicemacs-v2.org::*Nicemacs v2][Nicemacs v2:1]]
;; Be sensible
;; -----------

(use-package unfill
  :ensure t
  :bind ("M-q" . unfill-toggle))

(nice-leader
  "q r" 'restart-emacs
  "q q" 'save-buffers-kill-emacs
  "z j" 'text-scale-decrease
  "z k" 'text-scale-increase)

(defun nice-pop-out-window ()
  "Pop the current window out into a new frame.

If there is only a single window then do nothing because it is
already in its own frame."
  (interactive)
  (unless (one-window-p)
    (let ((current-buffer (current-buffer)))
      (delete-window)
      (display-buffer-pop-up-frame current-buffer nil))))

(defun nice-select-all ()
  "Select the entire buffer."
  (interactive)
  (evil-goto-first-line)
  (evil-visual-line)
  (evil-goto-line))

(global-set-key (kbd "C-a") 'nice-select-all)
;; Nicemacs v2:1 ends here

;; [[file:nicemacs-v2.org::*Project management][Project management:1]]
;; Put a `.dir-locals.el` file in the root of a project so `project`
;; (and consequently `eglot`) know where the root of your project is.
;; An example might be the following:
;;
;; #+begin_src elisp
;; ((python-mode
;;   (python-indent-offset . 4))
;;  (ess-r-mode
;;   (fill-column . 100)))
;; #+end_src
;;
(use-package project
  :config
  (add-to-list 'project-vc-extra-root-markers ".dir-locals.el"))
;; Project management:1 ends here

;; [[file:nicemacs-v2.org::*Which-key][Which-key:1]]
;; The which-key package is a great way to be reminded of what keys
;; are available from the start of a key sequence.
(use-package which-key
  :ensure t
  :config
  (which-key-mode)
  (setq which-key-idle-delay 0.3))

(setq key-description-pairs
      '(("SPC a" . "AI")
        ("SPC a m" . "Modes and models")
        ("SPC a s" . "Send context")
        ("SPC b" . "Buffers/Babel")
        ("SPC b s" . "Scratch buffers")
        ("SPC c" . "Cursors")
        ("SPC d" . "Delete")
        ("SPC f" . "Files/Dired")
        ("SPC F" . "Frame")
        ("SPC g" . "Git (magit)")
        ("SPC g c" . "Commits")
        ("SPC H" . "HELP!!!")
        ("SPC H d" . "Describe")
        ("SPC m" . "Major")
        ("SPC m v" . "EnVironment")
        ("SPC m d" . "devtools (ESS)")
        ("SPC m c" . "Code lint/format")
        ("SPC q" . "Quit/Exit")
        ("SPC s" . "Shell/Search")
        ("SPC S" . "Spelling")
        ("SPC t" . "Toggles")
        ("SPC t t" . "Themes and fonts")
        ("SPC v" . "Visitors")
        ("SPC v b" . "Bibtex")
        ("SPC v f" . "Files")
        ("SPC v d" . "Directories")
        ("SPC v m" . "Bookmarks")
        ("SPC w" . "Windows")
        ("SPC y" . "Yasnippet")
        ("SPC z" . "Zoom (without a mouse)")))

(dolist (pair key-description-pairs)
  (which-key-add-key-based-replacements (car pair) (cdr pair)))

(which-key-add-major-mode-key-based-replacements
  'emacs-lisp-mode "SPC m s" "Evaluate Lisp")

(which-key-add-major-mode-key-based-replacements
  'ess-r-mode
  "SPC m s" "Evaluate R code"
  "SPC m g" "Code navigation"
  "SPC m c" "Code tools")

(dolist (mode '(python-mode python-ts-mode))
  (which-key-add-major-mode-key-based-replacements
    mode
    "SPC m s" "Send to Python"
    "SPC m g" "Code navigation"
    "SPC m c" "Refactoring"))

(which-key-add-major-mode-key-based-replacements
  'markdown-mode "SPC m s" "Send region to R")

(which-key-add-major-mode-key-based-replacements
  'sql-mode "SPC m s" "Send to SQL")

(which-key-add-major-mode-key-based-replacements
  'org-mode "SPC m p" "Export and publish")
;; Which-key:1 ends here

;; [[file:nicemacs-v2.org::*Diff-ing files][Diff-ing files:1]]
;; Diffing files
;; -----------------------
;;
;; + f m a - will diff the aspell dictionary
;; + f m i - will diff the emacs init
;; + f m m - will prompt for two files to diff
;;
;; This uses `kompare' at the moment because `meld' is broken on my
;; machine...
(defmacro nice-diff-files (name fa fb key)
  "Generate function named nice-diff-NAME which opens a diffing program for
files FA and FB using SPC f m KEY."
  `(progn
     (defun ,(intern (format "nice-diff-%s" name)) ()
       (interactive)
       (async-shell-command ,(format "GDK_BACKEND=x11 meld %s %s &" fa fb)))
       ;; (async-shell-command ,(format "kompare %s %s &" fa fb)))
     (nice-leader ,(concat "f m " key) (intern ,(format "nice-diff-%s" name)))))

(nice-diff-files "init" "~/.emacs.d/init.el"
                 "/home/aez/nicemacs/nicemacs-v2.el"
                 "i")

(nice-diff-files "aspell" "~/.aspell.en.pws"
                 "/home/aez/nicemacs/resources/aspell.en.pws"
                 "a")


(defun nice-diff ()
  "Prompt for two files and show the difference between them using
`kompare`."
  (interactive)
  (let ((program "meld")
        (file1 (read-file-name "First file: "))
        (file2 (read-file-name "Second file: ")))
    (shell-command (format "GDK_BACKEND=x11 %s %s %s &" program file1 file2))))

(nice-leader "f m m" 'nice-diff)
;; Diff-ing files:1 ends here

;; [[file:nicemacs-v2.org::*Evil window management][Evil window management:1]]
(defmacro define-nice-window-move (name move-func)
  `(defun ,name ()
     (interactive)
     (,move-func 1)
     (let ((ov (make-overlay (point-min) (point-max))))
       (overlay-put ov 'window (selected-window))
       (overlay-put ov 'face '(:background "magenta"))
       (sit-for 0.1)
       (delete-overlay ov))))

(define-nice-window-move nice-window-up evil-window-up)
(define-nice-window-move nice-window-down evil-window-down)
(define-nice-window-move nice-window-left evil-window-left)
(define-nice-window-move nice-window-right evil-window-right)

(defun nice-balance-windows-alt ()
  "Balance windows such that the current window receives a certain
amount of the of the frame's width and height."
  (interactive)
  (balance-windows)
  (let* ((proportion 0.7)
         (frame-width (frame-width))
         (frame-height (frame-height))
         (desired-width (floor (* proportion frame-width)))
         (desired-height (floor (* proportion frame-height))))
    (enlarge-window-horizontally (- desired-width (window-width)))
    (enlarge-window (- desired-height (window-height)))))

;; C-x o  :: this will move you to the [o]ther window.
(nice-leader
  "k" 'nice-window-up
  "j" 'nice-window-down
  "h" 'nice-window-left
  "l" 'nice-window-right
  "w a" 'nice-balance-windows-alt
  "w b" 'balance-windows
  "w s" 'split-window-below
  "w v" 'split-window-right
  "w L" 'evil-window-move-far-right
  "w H" 'evil-window-move-far-left
  "w J" 'evil-window-move-very-bottom
  "w K" 'evil-window-move-very-top)
;; Evil window management:1 ends here

;; [[file:nicemacs-v2.org::*Shells][Shells:1]]
;; Shell stuff
;; -----------
;;

;; C-c C-t toggles copy-mode on/off in vterm. This is a useful mode
;; for scrolling through TUIs that produce a lot of output.
(use-package vterm
  :ensure t
  :commands vterm
  :config
  (setq vterm-shell "/bin/bash"
        vterm-max-scrollback 100000))

(defun nice-vterm-current-directory ()
  "Return the current working directory of the process in a vterm buffer.

This uses /proc so may be fragile..."
  (when (and (eq major-mode 'vterm-mode)
             (boundp 'vterm--process)
             vterm--process
             (process-live-p vterm--process))
    (let* ((pid (process-id vterm--process))
           (cwd-link (format "/proc/%d/cwd/" pid)))
      (when (file-exists-p cwd-link)
        (file-truename cwd-link)))))

(defun nice-vterm ()
  "Start `vterm'."
  (interactive)
  (vterm))

(defun nice-open-vterm ()
  "Switch to the most recently used live vterm buffer, or start one."
  (interactive)
  (let ((vterm-buffer
         (catch 'found
           (dolist (buffer (buffer-list))
             (with-current-buffer buffer
               (when (and (derived-mode-p 'vterm-mode)
                          (get-buffer-process buffer))
                 (throw 'found buffer)))))))
    (if vterm-buffer
        (switch-to-buffer vterm-buffer)
      (nice-vterm))))

(defun nice-ansi-term ()
  "Start `ansi-term'."
  (interactive)
  (let* ((shell (or explicit-shell-file-name shell-file-name "/bin/bash")))
    (ansi-term shell)))

(defun nice-open-ansi-term ()
  "Switch to the most recently used live term buffer, or start one."
  (interactive)
  (let ((term-buffer
         (catch 'found
           (dolist (buffer (buffer-list))
             (with-current-buffer buffer
               (when (and (derived-mode-p 'term-mode)
                          (term-check-proc buffer))
                 (throw 'found buffer)))))))
    (if term-buffer
        (switch-to-buffer term-buffer)
      (nice-ansi-term))))

(defun nice-eshell ()
  "Open an existing or new eshell buffer in a vertical split."
  (interactive)
  (let ((eshell-buffer (get-buffer "*eshell*"))
        (width (/ (frame-width) 2)))
    (split-window-horizontally)
    (other-window 1)
    (window-resize nil (- width (window-width)) t)
    (if eshell-buffer
        (switch-to-buffer eshell-buffer)
      (eshell))))

(defun nice-eshell-prompt ()
  (let* ((directory (abbreviate-file-name (eshell/pwd)))
         (parent (file-name-directory directory))
         (name (file-name-nondirectory directory))
         (base-prompt (concat (if parent
                                  (concat "... " (file-name-nondirectory (directory-file-name parent)) "/")
                                "")
                              name
                              " $ "))
         (trimmed-prompt (if (> (length base-prompt) 50)
                             (concat "[...] " (substring base-prompt (- (length base-prompt) 44)))
                           base-prompt)))
    (if (string-match-p "~" trimmed-prompt)
        (replace-regexp-in-string "^\\.\\.\\. " "" trimmed-prompt)
      trimmed-prompt)))

(setq eshell-prompt-function 'nice-eshell-prompt)

(setq eshell-cmpl-ignore-case t)
(nice-leader
  "s e" 'eshell
  "s a" 'nice-ansi-term
  "s v" 'nice-vterm
  "s i" 'ielm
  "s r" 'R
  "s p" 'run-python
  "'" 'nice-open-vterm)

(defun cdf (filepath)
  "Change the current directory in Eshell to the directory of
 FILEPATH."
  (let ((dir (file-name-directory filepath)))
    (when (file-directory-p dir)
      (eshell/cd dir))))

;; (defun nice-eshell-mode-setup ()
;;   (setenv "TERM" "dumb")
;;   (setenv "GIT_PAGER" "cat"))

(add-hook 'eshell-mode-hook 'nice-eshell-mode-setup)
;; Shells:1 ends here

;; [[file:nicemacs-v2.org::*Dired][Dired:1]]
;; Dired
;; -----
;;
;; - R :: mv
;; - C :: cp
;; - + :: mkdir
;; - - :: cd ../
;; - m :: mark a file
;; - u :: unmark a file
;; - d :: flag file for deletion
;; - x :: execute deletion
;;
(use-package dired
  :bind (:map dired-mode-map
              ("-" . dired-up-directory)
              ("<tab> RET" . dired-do-open)
              ("TAB RET" . dired-do-open))
  :config
  (setq dired-listing-switches "-alh")
  (setq dired-dwim-target t))
;; Dired:1 ends here

;; [[file:nicemacs-v2.org::*Dired][Dired:2]]
(add-to-list 'revert-without-query "\\.png$")
;; Dired:2 ends here

;; [[file:nicemacs-v2.org::*Buffers, files, and dired][Buffers, files, and dired:1]]
;; Buffer stuff
;; ------------
(require 'ibuffer)

(defface ibuffer-modified-buffer
  '((t (:foreground "white"
        :weight bold
        :background "red")))
  "Face used for highlighting unsaved buffers in IBuffer.")

;; Declare that IBuffer should use the `ibuffer-modified-buffer' face
;; for modified buffers so that they stand out.
(add-hook 'ibuffer-mode-hook
          (lambda ()
            (ibuffer-auto-mode 1)
            (ibuffer-switch-to-saved-filter-groups "default")
            (add-to-list 'ibuffer-fontification-alist
                         '(0 (buffer-modified-p) 'ibuffer-modified-buffer))))

;; File stuff
;; ----------

(defun nice-revert-buffer ()
  "Revert the current buffer, confirming only if modified."
  (interactive)
  (revert-buffer :ignore-auto (not (buffer-modified-p)))
  (message "Reverted the buffer."))

(global-set-key (kbd "<f5>") #'nice-revert-buffer)

(nice-leader
  "b r" 'revert-buffer
  "b l" 'ibuffer
  "s f" 'find-name-dired
  "f f" 'find-file
  "f l" 'find-file-literally
  "f t" 'nice-touch-file
  "f F" 'find-file-other-frame
  "f s" 'save-buffer
  "f d" 'nice-dired
  "b b" 'switch-to-buffer
  "d b" 'kill-buffer           ; C-x k
  "d w" 'delete-window         ; C-x 0
  "d F" 'delete-frame          ; C-x 5 0
  "F p" 'nice-pop-out-window
  "F d" 'delete-frame)

(defun nice-dired ()
  "Open Dired for the current context."
  (interactive)
  (let* ((buffer-mode major-mode)
         (dir
          (cond
           ((buffer-file-name)
            (file-name-directory (buffer-file-name)))

           ((eq buffer-mode 'dired-mode)
            (dired-current-directory))

           ((eq buffer-mode 'vterm-mode)
            (or (nice-vterm-current-directory)
                default-directory))

           ((or (eq buffer-mode 'term-mode)
                (eq buffer-mode 'eshell-mode)
                (eq buffer-mode 'inferior-ess-r-mode))
            (with-current-buffer
                (if (eq buffer-mode 'inferior-ess-r-mode)
                    (process-buffer
                     (ess-get-process ess-current-process-name))
                  (current-buffer))
              default-directory))

           (t
            (expand-file-name "~/")))))
    (dired (file-name-as-directory (expand-file-name dir)))))



(defun nice-touch-file ()
  "In the current dired buffer touch a new file with a name
retreived from the prompt."
  (interactive)
  (if (not (eq major-mode 'dired-mode))
      (error "Not in Dired mode"))
  (let ((filename (read-string "Filename: ")))
    (shell-command (format "touch %s" filename))
    (revert-buffer)))

(defmacro nice-scratch-buffer (mode key)
  "Create a `nice-scratch-buffer' function for MODE and bind it to KEY."
  (let ((func-name (intern (format "nice-scratch-buffer-%s" (symbol-name mode))))
        (docstring (format "Open the scratch buffer and set the major mode to `%s'." mode)))
    `(progn
       (defun ,func-name ()
         ,docstring
         (interactive)
         (switch-to-buffer "*scratch*")
         (,mode))
       (nice-leader ,key ',func-name))))
(nice-scratch-buffer text-mode "b s t")
(nice-scratch-buffer org-mode "b s o")
(nice-scratch-buffer emacs-lisp-mode "b s e")
(nice-scratch-buffer markdown-mode "b s m")
(nice-scratch-buffer bibtex-mode "b s b")
;; Buffers, files, and dired:1 ends here

;; [[file:nicemacs-v2.org::*STUFF 2][STUFF 2:1]]
;; Consult the oracle
;; ------------------

(nice-leader
  "H s" 'apropos
  "H d b" 'message-buffer-file-name
  "H d f" 'describe-function
  "H d m" 'describe-mode
  "H d p" 'describe-package
  "H d k" 'describe-key
  "H d v" 'describe-variable)

(defun message-buffer-file-name ()
  "Print the full path of the current buffer's file or directory to the
minibuffer and store this on the kill ring."
  (interactive)
  (let ((path (or buffer-file-name
                  (and (eq major-mode 'dired-mode)
                       (dired-current-directory)))))
    (when path
      (kill-new path)
      (message path))))

(defun message-link-at-point ()
  "Print the full path of a link at the point so we know where this
will take us."
  (interactive)
  (let* ((link (org-element-context))
         (link-file-name (org-element-property :path link)))
    (when (eq (org-element-type link) 'link)
      (kill-new link-file-name)
      (message "%s" link-file-name))))

(nice-leader "H l m" 'message-link-at-point)

;; Learn from your past
;; --------------------

(defmacro nice-rgrep-directory (dname path pattern key)
  "Create a function that calls `rgrep' on the specified DIRECTORY
and binds it to a KEY.

DNAME is the name of the directory used to generate the function
name.
PATH is the path to the directory to be searched.
KEY is the keybinding (as a string) to trigger the rgrep function."
  `(progn
     (defun ,(intern (format "nice-rgrep-%s" dname)) ()
       ,(format "Search for a string in %s using rgrep." dname)
       (interactive)
       (rgrep (read-string "Search terms: ") ,pattern ,path))
     (nice-leader ,(concat "s g " key) (intern ,(format "nice-rgrep-%s" dname)))))

(nice-rgrep-directory "website" "~/public-site/org" "*" "w")
(nice-rgrep-directory "notes" "~/public-site/org/notes" "*" "n")
(nice-rgrep-directory "journal" "~/Documents/journal" "*.org" "j")
(nice-rgrep-directory "reviews" "~/Documents/bibliography" "*" "r")

(defun nice-rgrep-here ()
  "Search recursively from the current Dired directory or `default-directory'."
  (interactive)
  (rgrep (read-string "Search terms: ") "*"
	 (if (derived-mode-p 'dired-mode) (dired-current-directory)
	   default-directory)))

(nice-leader "s g ." #'nice-rgrep-here)

;; Be virtuous and lead by example
;; ===============================

(setq-default major-mode
              (lambda ()
                (unless buffer-file-name
                  (let ((buffer-file-name (buffer-name)))
                    (set-auto-mode)))))
(setq confirm-kill-emacs #'yes-or-no-p)
(recentf-mode t)

(setq read-buffer-completion-ignore-case t
      read-file-name-completion-ignore-case t
      completions-format 'one-column    ; the one-column is less
                                        ; overwhelming.
      completion-ignore-case t)

(define-key completion-in-region-mode-map (kbd "TAB")
            #'minibuffer-choose-completion)
(define-key completion-in-region-mode-map (kbd "<tab>")
            #'minibuffer-choose-completion)


;; Be powerful with packages
;; =========================

;; Obfuscate the text on the screen if there is no movement for 60
;; seconds.
(require 'zone)
(zone-when-idle 0)
(setq zone-programs [zone-pgm-whack-chars])


;; NXML
;; ----

;; u - up to parent.
;; p - previous tag.
;; n - next tag.
(with-eval-after-load 'nxml-mode
  (nice-local-leader
    :keymaps 'nxml-mode-map
    "u" #'nxml-backward-up-element
    "p" #'nxml-backward-element
    "n" #'forward-sexp))
;; STUFF 2:1 ends here

;; [[file:nicemacs-v2.org::*STUFF 4][STUFF 4:1]]
(defun nice-insert-pound-symbol ()
  "Insert the pound (£) symbol at point."
  (interactive)
  (insert "£"))

(nice-leader
    "y e" 'emoji-list
    "y p" 'nice-insert-pound-symbol)
;; STUFF 4:1 ends here

;; [[file:nicemacs-v2.org::*Configuration][Configuration:1]]
;; Magit
;; -----
(use-package magit
  :ensure t
  :config
  (setq magit-display-buffer-function
        #'magit-display-buffer-fullframe-status-v1)
  ;; (setenv "SSH_AUTH_SOCK" "<ADD THE CORRECT PATH HERE>")
  (setenv "SSH_AUTH_SOCK" "/run/user/1000/keyring/ssh")
  (nice-leader
    "g s" 'nice/magit-status
    "g q" 'with-editor-cancel))
;; Configuration:1 ends here

;; [[file:nicemacs-v2.org::*Configuration][Configuration:2]]
(defvar nice/temp-window-configuration nil
  "Temporary variable to hold the window configuration.")

(defun nice/magit-status ()
  "Save the current window configuration and open Magit status."
  (interactive)
  (setq nice/temp-window-configuration (current-window-configuration))
  (magit-status))

(defun nice/magit-quit ()
  "Restore the window configuration from before opening Magit status."
  (interactive)
  (when nice/temp-window-configuration
    (set-window-configuration nice/temp-window-configuration)
    (setq nice/temp-window-configuration nil)))
;; Configuration:2 ends here

;; [[file:nicemacs-v2.org::*Configuration][Configuration:3]]
(defmacro nice-canned-commit-message (fname cmessage key)
  "Define a canned commit message function with an Evil key binding.

  This macro takes in three arguments:
  - FNAME: A string that will be used to construct the function name.
  - CMESSAGE: A string that represents the canned commit message.
  - KEY: A string that represents the keybinding for the function using the Evil leader.

  The function created by this macro generates a commit message with a timestamp by
  concatenating the specified CMESSAGE string with the current day and time. The commit
  is created using `magit-commit-create', which is invoked with the `--edit` option to
  open the commit message in an editor. The function is bound to the Evil leader key
  sequence `g c KEY`, where `KEY` is the specified key string.

  Example usage:
  (nice-canned-commit-message \"my-canned-commit\" \"Fix some bugs\" \"c\")"
  `(progn
     (defun ,(intern (format "nccm-%s" fname)) ()
       "Generate a canned commit message with a timestamp."
       (interactive)
       (let ((commit-message (format "%s %s"
                                     ,cmessage
                                     (downcase (format-time-string "%A %l:%M %p")))))
         (magit-commit-create (list "--edit" (concat "-m \"" commit-message "\"")))))
     (nice-leader ,(concat "g c " key) (intern ,(format "nccm-%s" fname)))))

(nice-canned-commit-message emacs "update emacs config" "e")
(nice-canned-commit-message bibtex "update bibtex entries" "b")
(nice-canned-commit-message flashcards "flashcards" "f")
(nice-canned-commit-message notes "update notes" "n")
(nice-canned-commit-message review "update reading list" "r")
(nice-canned-commit-message spelling "update spelling cheatsheet" "s")
(nice-canned-commit-message website "update website" "w")
(nice-canned-commit-message yasnippet "yasnippet" "y")
;; Configuration:3 ends here

;; [[file:nicemacs-v2.org::*Emacs lisp][Emacs lisp:1]]
;; Emacs Lisp
;; ----------

(setq pp-max-width 70)
(setq pp-use-max-width t)

(defun pp-sexp-to-kill-ring ()
  "Pretty-print the S-expression under the cursor and add it to the
kill ring."
  (interactive)
  (let ((sexp (read (thing-at-point 'sexp)))
        (temp-buffer (generate-new-buffer "*temp*")))
    (with-current-buffer temp-buffer
      (pp-emacs-lisp-code sexp)
      (kill-new (buffer-string)))
    (kill-buffer temp-buffer)))

(defun nice-pretty-print-sexp ()
  "Pretty-print and indent the expression immediately after point."
  (interactive)
  (indent-pp-sexp t))

(with-eval-after-load 'elisp-mode
  (nice-local-leader
    :keymaps 'emacs-lisp-mode-map
    "s c" #'eval-last-sexp
    "s b" #'eval-buffer
    "s r" #'eval-region
    "c l" #'nice-pretty-print-sexp))
;; Emacs lisp:1 ends here

;; [[file:nicemacs-v2.org::*Emacs Speaks Statistics (ESS)][Emacs Speaks Statistics (ESS):1]]
;; Emacs Speaks Statistics (ESS)
;; -----------------------------

(use-package ess
  :ensure t
  :init
  (setq ess-etc-directory (concat (car (directory-files "~/.emacs.d/elpa/" t "ess-[0-9]+")) "/etc/"))
  :mode ("\\.Rmd" . Rmd-mode)
  :config
  (setq ess-default-style 'DEFAULT
        ess-history-file nil)
  (nice-local-leader
    :keymaps 'ess-r-mode-map
    "s b" #'ess-eval-buffer
    "s r" #'ess-eval-region
    "s u" #'nice-ess-eval-to-current-line
    "s d" #'nice-ess-eval-from-current-line
    "s c" #'ess-eval-region-or-line-visibly-and-step
    "s s" #'ess-eval-region-or-function-or-paragraph-and-step
    "c l" #'nice-code-lint-buffer-r
    "c i" #'indent-region
    "c r" #'eglot-rename
    "'"   #'ess-switch-to-inferior-or-script-buffer
    "g d" #'xref-find-definitions
    "g r" #'xref-find-references
    "g b" #'xref-go-back))

(defun nice-ess-eval-to-current-line ()
  "Evaluate all code from the start of the buffer up to and including the current line."
  (interactive)
  (ess-eval-region (point-min) (line-end-position) t))

(defun nice-ess-eval-from-current-line ()
  "Evaluate all code from the current line down to the end of the buffer."
  (interactive)
  (ess-eval-region (line-beginning-position) (point-max) t))

(use-package quarto-mode
  :ensure t)

(defun nice-code-lint-buffer-r ()
  "Lint the current R buffer using lintr."
  (interactive)
  (ess-eval-linewise "library(lintr)\n")
  (ess-eval-linewise (format "print(lint(\"%s\"))\n" buffer-file-name)))
;; Emacs Speaks Statistics (ESS):1 ends here

;; [[file:nicemacs-v2.org::*Python][Python:1]]
;; Python
;; ------
;;
;; Use `pyvenv-activate' to activate a virtual environment.

(use-package pyvenv
  :ensure t)

(use-package python
  :ensure t
  :config
  (setq python-shell-interpreter "python3")
  (setq python-indent-offset 4)

  (nice-local-leader
    :keymaps '(python-mode-map python-ts-mode-map)
    "v a" #'pyvenv-activate
    "s b" #'python-shell-send-buffer
    "s r" #'python-shell-send-region
    "'"   #'run-python
    "c r" #'eglot-rename
    "g d" #'xref-find-definitions
    "g r" #'xref-find-references
    "g b" #'xref-go-back))

(use-package snakemake-mode
  :ensure t)

(use-package yaml-mode
  :ensure t)

(use-package indent-guide
  :ensure t
  :hook (python-mode . indent-guide-mode)
  :config
  (setq indent-guide-char "|")
  (setq indent-guide-recursive t))

;; Python:1 ends here

;; [[file:nicemacs-v2.org::*LaTeX/BibTeX][LaTeX/BibTeX:1]]
;; LaTeX/BibTeX
  ;; ------------
  ;;
  (require 'bibtex)

  (defun most-recent-file (files)
    "Return the most recent file from a list of FILES.
  FILES should be a list of file paths as strings."
    (when (and files (seq-every-p #'stringp files))
      (cl-flet* ((file-mod-time (file)
                   (nth 5 (file-attributes file)))
                 (mod-time-less-p (a b)
                   (time-less-p (file-mod-time b)
                                (file-mod-time a))))
        (car (sort files #'mod-time-less-p)))))

  (defun copy-file-with-bib-extension (file-path)
    "Create a copy of the file at FILE-PATH with a .bib extension."
    (let* ((file-name (file-name-nondirectory file-path))
           (file-base-name (file-name-sans-extension file-name))
           (new-file-name (concat file-base-name ".bib"))
           (new-file-path (concat (file-name-directory file-path) new-file-name)))
      (copy-file file-path new-file-path t)
      new-file-path))

  (defun nice-visit-last-bib ()
    "Visit the most recent BIB file in Downloads. If there is a TXT
  file that is younger than the last BIB file, send a message to
  indicate this."
    (interactive)
    (let* ((bib-files (directory-files "~/Downloads" t ".*bib" "ctime"))
           (most-recent-bib (most-recent-file bib-files))
           (txt-files (directory-files "~/Downloads" t ".*txt" "ctime"))
           (most-recent-txt (most-recent-file txt-files)))
      (if most-recent-bib
          (if (and most-recent-txt
                   (time-less-p (nth 5 (file-attributes most-recent-bib))
                                (nth 5 (file-attributes most-recent-txt))))
              (progn (message (concat "A more recent .txt file exists: " most-recent-txt))
                     (find-file (copy-file-with-bib-extension most-recent-txt)))
            (find-file most-recent-bib))
        (message "No bib files found in ~/Downloads/"))))

  (defun nice-ris2bib ()
    "Convert the most recent RIS file in my downloads to a BIB
  file. Signal an error if there are no RIS files or if the
  conversion fails."
    (interactive "*")

    (let* ((all-ris-files (directory-files "~/Downloads" t ".*ris"))
           (ris-filepath (most-recent-file all-ris-files))
           (target-bib "~/Downloads/new.bib")
           (ris2xml-command (format "ris2xml \"%s\" | xml2bib > %s" ris-filepath
                                    target-bib))
           (command-result (shell-command ris2xml-command)))
      (unless ris-filepath
        (error "No RIS files found in the directory"))
      (unless (zerop command-result)
        (error "Conversion from RIS to BIB failed with error code: %s" command-result))))

  (defun nice-bibtex-braces ()
    "Wrap upper case letters with brackets for bibtex titles within
  the selected region."
    (interactive)
    (if (use-region-p)
        (let ((start (region-beginning))
              (end (region-end))
              (case-fold-search nil))
          (save-excursion
            (goto-char start)
            (while (re-search-forward "\\([A-Z]+\\)" end t)
              (replace-match (format "{%s}" (match-string 0)) t))))
      (message "No region selected.")))

  (defun nice-browse-url-of-doi ()
    "Open the DOI of the current bibtex entry in the web browser."
    (interactive)
    (save-excursion
      (bibtex-beginning-of-entry)
      (let ((doi (bibtex-autokey-get-field "doi")))
        (if doi
            (browse-url (concat "https://doi.org/" doi))
          (message "No DOI found for this entry")))))

  (nice-leader
    "v b l" 'nice-visit-last-bib
    "v b d" 'nice-browse-url-of-doi
    "v b r" 'nice-ris2bib)

  (nice-local-leader
    :keymaps 'bibtex-mode-map
    "b b" #'nice-bibtex-braces
    "b f" #'bibtex-reformat)

;;--------------------------------------------------------------------
;; Setting a buffer local variable to the compilation script allows
;; you to run the compilation with `SPC m p`.
;;
;; % Local Variables:
;; % nice-latex-project-script: "compile.sh"
;; % End:
;;
(defvar-local nice-latex-project-script nil
  "Script to run, relative to the directory of this LaTeX file.")

(defun nice-latex-run-project-script ()
  "Run this LaTeX buffer's project script."
  (interactive)
  (unless buffer-file-name
    (user-error "This buffer is not visiting a file"))
  (unless nice-latex-project-script
    (user-error "Set nice-latex-project-script for this file"))
  (let* ((default-directory (file-name-directory buffer-file-name))
         (script (expand-file-name nice-latex-project-script)))
    (unless (and (file-regular-p script) (file-executable-p script))
      (user-error "Script is missing or not executable: %s" script))
    (compilation-start (shell-quote-argument script))))
;;--------------------------------------------------------------------

(use-package tex
  :ensure auctex
  :defer t
  :mode ("\\.tex\\'" . LaTeX-mode)
  :init
  (setq TeX-auto-save t
        TeX-parse-self t
        TeX-PDF-mode t)
  :hook
  ((LaTeX-mode . turn-on-reftex)
   (LaTeX-mode . outline-minor-mode)
   (LaTeX-mode . LaTeX-math-mode)
   (LaTeX-mode . flyspell-mode))
  :config
  (nice-local-leader
    :keymaps 'LaTeX-mode-map
    "t" #'reftex-toc
    "j" #'outline-next-visible-heading
    "k" #'outline-previous-visible-heading
    "p" #'nice-latex-run-project-script
    "c" #'reftex-citation))

(use-package reftex
  :ensure nil                       ; Included with Emacs
  :defer t
  :init
  (setq reftex-plug-into-AUCTeX t))
;; LaTeX/BibTeX:1 ends here

;; [[file:nicemacs-v2.org::*LaTeX/BibTeX][LaTeX/BibTeX:2]]
(with-eval-after-load 'ox-latex
  (add-to-list 'org-latex-classes
               '("scrartcl"
                 "\\documentclass{scrartcl}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))))

(with-eval-after-load 'ox-latex
  (setq org-latex-src-block-backend 'listings))
(with-eval-after-load 'ox-latex
  (add-to-list 'org-latex-packages-alist '("" "listings")))
(with-eval-after-load 'ox-latex
  (add-to-list 'org-latex-packages-alist '("" "xcolor")))
;; LaTeX/BibTeX:2 ends here

;; [[file:nicemacs-v2.org::*Markdown][Markdown:1]]
;; Markdown-mode
;; -------------

(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.Rmd\\'" . markdown-mode))
  :config
  (nice-local-leader
    :keymaps 'markdown-mode-map
    "s r" #'ess-eval-region
    "'"   #'ess-switch-to-inferior-or-script-buffer))
;; Markdown:1 ends here

;; [[file:nicemacs-v2.org::*Org-mode][Org-mode:1]]
;; Org-Mode
;; ========

;; FIXME Work out why the configuration based approach does not work!
(setq org-return-follows-link t)

(setq org-confirm-babel-evaluate t)
(defun nice-org-mode-hook ()
  "Set up `org-mode' specific keybindings."
  (local-set-key (kbd "<tab>") #'org-cycle))

(add-hook 'org-mode-hook #'nice-org-mode-hook)

(setq initial-major-mode 'org-mode
      initial-scratch-message nil)

;; Provides aliases which are easier to remember.
(defalias 'nice-export #'org-export-dispatch)
(defalias 'nice-beamer #'org-beamer-export-to-pdf)
(defalias 'nice-html #'org-html-export-to-html)
(defalias 'nice-publish-this #'org-publish-current-file)

;; Mode-specific bindings, all prefixed with SPC m.
(with-eval-after-load 'org
  (nice-local-leader
    :keymaps 'org-mode-map
    "RET"   #'org-open-at-point
    "e"     #'org-export-dispatch
    "p t"   #'nice-publish-this
    "p b"   #'nice-beamer
    "p h"   #'nice-html
    "a s"   #'org-schedule
    "t l" #'org-latex-preview
    "t i" #'org-toggle-inline-images))

;; Org-mode:1 ends here

;; [[file:nicemacs-v2.org::*Anki][Anki:1]]
;; Anki-editor
;; -----------
;;
;; You will need to have the Anki application running to use this
;; package fully. The `anki-editor-sync-collection' command
;; synchronizes the local version to the web collection (so seems to
;; be more of a "pull" operation). The `anki-editor-push-notes'
;; command is needed to push the current collection to the web.
;;
(defun nice-anki-sync ()
  "Synchronise AnkiWeb, push Org notes, then synchronise again."
  (interactive)
  ;; Ensure anki-editor-mode is available and enabled.
  (require 'anki-editor)
  (anki-editor-mode 1)
  (anki-editor-sync-collection)
  (anki-editor-push-notes)
  (save-buffer)
  (anki-editor-sync-collection)
  (message "Anki synchronisation finished."))
;; Anki:1 ends here
;; [[file:nicemacs-v2.org::*Writing natural language][Writing natural language:1]]
;; Write well
;; ----------

;; TODO Configure the =dictionary= command so that it works off of a
;; local copy of Webster's

(setq sentence-end-double-space nil)

(use-package flyspell
  :config
  (setq ispell-program-name "aspell")
  (setq ispell-personal-dictionary "~/.aspell.en.pws")
  (set-face-attribute 'flyspell-duplicate nil
                      :underline nil
                      :foreground "white"
                      :background "red")
  (set-face-attribute 'flyspell-incorrect nil
                      :underline nil
                      :foreground "white"
                      :background "red"))

(use-package lorem-ipsum)

(defun nice-diff-dictionaries ()
  "Run ediff on the current ispell-personal-dictionary and the
backup dictionary."
  (interactive)
  (let ((backup-dictionary
         (concat nice-resources-dir "/aspell.en.pws")))
    (ediff-files ispell-personal-dictionary backup-dictionary)))

(nice-leader
  "t S" 'flyspell-mode ; toggle flyspell on/off.
  "S b" 'flyspell-buffer
  "S n" 'flyspell-goto-next-error
  "S r" 'flyspell-region
  "S c" 'flyspell-correct-word-before-point
  "S d" 'nice-diff-dictionaries)

(use-package writegood-mode)

(setq words-to-add
      '("many" "various" "very" "quite" "somewhat" "several"
        "extremely" "exceedingly" "fairly" "rather" "remarkably" "few"
        "surprisingly" "mostly" "largely" "almost" "nearly" "in which"
        "generally" "virtually" "essentially" "often" "substantially"
        "significantly" "considerably" "typically" "widely" "really"
        "actually" "basically" "certainly" "possibly" "probably"
        "arguably" "likely" "apparently" "clearly" "naturally"
        "obviously" "seemingly" "surely" "somewhat" "allegedly"
        "supposedly" "purportedly" "perhaps" "maybe" "kind of"
        "sort of" "potentially" "ultimately" "respectively"))
(cl-loop for word in words-to-add
         unless (member word writegood-weasel-words)
         do (add-to-list 'writegood-weasel-words word))

;; (nice-leader "t w" 'writegood-mode)

;; Formatting text
;; ---------------
;;
;; Some useful functions for writing in natural language.
;;
;; - nice-org-wrapped-lines
;; - nice-org-single-long-line
;; - nice-org-each-sentence-new-line
;;

(defun nice-org-wrapped-lines ()
  "Formats the current paragraph to have wrapped lines at 70."
  (interactive)
  (setq fill-column 70)
  (fill-paragraph)
  (message "Wrapped lines at 70 characters."))

(defun nice-org-single-long-line ()
  "Formats the current paragraph into a single long line."
  (interactive)
  (save-excursion
    (let ((start (progn (backward-paragraph 1) (point)))
          (end (progn (forward-paragraph 1) (point))))
      (goto-char start)
      (while (re-search-forward "[ \t]*\n[ \t]*" end t)
        (replace-match " "))))
  (message "Single long line."))

(defun nice-org-each-sentence-new-line ()
  "Puts each sentence of the current paragraph on a new line."
  (interactive)
  (save-excursion
    (let ((end (save-excursion (forward-paragraph) (point)))
          (beg (save-excursion (backward-paragraph) (point))))
      (goto-char beg)
      (while (< (point) end)
        (forward-sentence)
        ;; Insert newline at the end of a sentence, unless it's the last one.
        (unless (or (= (point) end) (eobp))
          (insert "\n")))))
  (message "Each sentence on a new line."))
;; Writing natural language:1 ends here

;; [[file:nicemacs-v2.org::*Agenda and calendar (org-mode)][Agenda and calendar (org-mode):1]]
;; Org-agenda
;; ----------
;;
;; - `n/p' to move up and down lines.
;; - `v-d' will show the day view.
;; - `v-w' the week view.
;; - `v-m' the month view.
;; - `v-SPC' resets the view.
;; - `.' goes to today.
;; - `j' will /jump/ to a date (selected via calendar).
;; - `t' will cycle through TODO/DONE
;; - `S-<left/right>' moves the scheduled date backwards/forwards
;; - `r' rebuilds the agenda view
;; - `s' in agenda view will save the current org files.
;;
(setq org-agenda-start-day "-14d"
      org-agenda-span 30
      org-agenda-start-on-weekday nil
      org-agenda-start-with-log-mode t
      org-agenda-window-setup 'other-frame
      org-log-done 'time
      org-log-schedule 'time)

(setq org-todo-keywords
      '((sequence "TODO" "DONE")
        (sequence "MEETING" "|" "DONE")
        (sequence "SEMINAR" "|" "DONE")
        (sequence "RESEARCH" "|" "DONE")
        (sequence "ADMIN" "|" "DONE")
        (sequence "DEADLINE" "|" "DONE")
        (sequence "TEACHING" "|" "DONE")
        (sequence "SOCIAL" "|" "DONE")))

(setq org-todo-keyword-faces
      `(("MEETING" . ,(boxed-face "magenta"))
        ("SEMINAR" . ,(boxed-face "magenta"))
        ("RESEARCH" . ,(boxed-face "dark green" "light green"))
        ("DEADLINE" . ,(boxed-face "red" "white"))
        ("ADMIN" . ,(boxed-face "red" "white"))
        ("TEACHING" . ,(boxed-face "magenta"))
        ("SOCIAL" . ,(boxed-face "blue" "#E6ECFF"))))

(defun nice-org-agenda-goto-today-advice-after (&rest _args)
  "Adjust the window after calling `org-agenda-goto-today'."
  (recenter-top-bottom 4))

(advice-add 'org-agenda-goto-today
            :after #'nice-org-agenda-goto-today-advice-after)
;; Agenda and calendar (org-mode):1 ends here

;; [[file:nicemacs-v2.org::*Literate programming][Literate programming:1]]
;; Literate programming

(use-package polymode
  :ensure t
  :mode ("\\.org$" . poly-org-mode)
  :config
  (add-to-list 'auto-mode-alist '("\\.org$" . poly-org-mode)))

(use-package poly-R
  :ensure t
  :after polymode)

(use-package poly-org
  :ensure t
  :after polymode)

(org-babel-do-load-languages
 'org-babel-load-languages
 '((R . t)
   (plantuml . t)
   (python . t)))

(defun nice-detangle-nicemacs-v2 ()
  "Detangle the nicemacs-v2.el file."
  (interactive)
  (let ((nicemacs-v2-source (expand-file-name "nicemacs-v2.el" nice-nicemacs-directory)))
    (org-babel-detangle nicemacs-v2-source)))


(setq org-image-actual-width 300)
;; Literate programming:1 ends here

;; [[file:nicemacs-v2.org::*Website/Publishing][Website/Publishing:1]]
;; The htmlize package is needed to get syntax highlighting
(use-package htmlize
  :ensure t)

(defun nice-publish-homepage ()
  "Copy my website homepage if it exists."
  (interactive)
  (let* ((notes-root "~/public-site/org/")
         (misc-papers-root "~/public-site/org/misc/papers/")
         (misc-root "~/public-site/org/misc/")
         (local-notes (concat notes-root "index-notes.html"))
         (remote-notes (concat nice-website-directory "notes.html"))
         (local-mininyan (concat notes-root "mininyan.js"))
         (remote-mininyan (concat nice-website-directory "mininyan.js"))
         (local-landing (concat notes-root "index-academic.html"))
         (remote-landing (concat nice-website-directory "index.html"))
         (local-css (concat notes-root "microgram.css"))
         (remote-css (concat nice-website-directory "microgram.css"))
         (local-css-toc (concat notes-root "microgram-toc.css"))
         (remote-css-toc (concat nice-website-directory "microgram-toc.css"))
         ;; -----------------------------------------
         (local-loltex (concat misc-root "loltex.py"))
         (remote-loltex (concat nice-website-directory "misc/loltex.py"))
         ;; -----------------------------------------
         (local-misc-index (concat misc-papers-root "index.html"))
         (remote-misc-index (concat nice-website-directory "misc/papers/index.html"))
         (local-misc-data (concat misc-papers-root "data.min.json"))
         (remote-misc-data (concat nice-website-directory "misc/papers/data.min.json"))
         (local-misc-script (concat misc-papers-root "script.min.js"))
         (remote-misc-script (concat nice-website-directory "misc/papers/script.min.js")))
    (when (file-exists-p local-notes)
      (copy-file local-notes remote-notes t)
      (message "Copied %s to %s" local-notes remote-notes))
    (when (file-exists-p local-mininyan)
      (copy-file local-mininyan remote-mininyan t)
      (message "Copied %s to %s" local-mininyan remote-mininyan))
    (when (file-exists-p local-landing)
      (copy-file local-landing remote-landing t)
      (message "Copied %s to %s" local-landing remote-landing))
    (when (file-exists-p local-css)
      (copy-file local-css remote-css t)
      (message "Copied %s to %s" local-css remote-css))
    (when (file-exists-p local-css-toc)
      (copy-file local-css-toc remote-css-toc t)
      (message "Copied %s to %s" local-css-toc remote-css-toc))
    ;; -----------------------------------------
    (when (file-exists-p local-loltex)
      (copy-file local-loltex remote-loltex t)
      (message "Copied %s to %s" local-loltex remote-loltex))
    ;; -----------------------------------------
    (when (file-exists-p local-misc-index)
      (copy-file local-misc-index remote-misc-index t)
      (message "Copied %s to %s" local-misc-index remote-misc-index))
    (when (file-exists-p local-misc-data)
      (copy-file local-misc-data remote-misc-data t)
      (message "Copied %s to %s" local-misc-data remote-misc-data))
    (when (file-exists-p local-misc-script)
      (copy-file local-misc-script remote-misc-script t)
      (message "Copied %s to %s" local-misc-script remote-misc-script))))

;; The following projects are available for publishing when the
;; `org-publish' command is given. Note that there are some
;; "components" below this that publish several of these things
;; together (without doing everything). For example,
;;
;; - R (the plotting galleries)
;; - ml (the blog files)
;;
;; NOTE if you want to publish only a single file you are visiting,
;; use the `org-publish-current-file' command.
(setq org-publish-project-alist
      `(("website-notes-org-files"
         :base-directory "~/public-site/org/notes/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/notes/"
         :publishing-function org-html-publish-to-html)
        ("website-teaching-org-files"
         :base-directory "~/public-site/org/teaching/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/teaching/"
         :publishing-function org-html-publish-to-html)
        ("website-teaching-static"
         :base-directory "~/public-site/org/teaching/"
         :base-extension "css\\|pdf"
         :publishing-directory "~/aezarebski.github.io/teaching/"
         :recursive t
         :publishing-function org-publish-attachment)
        ("website-lists-org-files"
         :base-directory "~/public-site/org/lists/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/lists/"
         :publishing-function org-html-publish-to-html)
        ("website-images-static"
         :base-directory "~/public-site/org/images/"
         :base-extension "png\\|svg"
         :publishing-directory "~/aezarebski.github.io/images/"
         :publishing-function org-publish-attachment)
        ("website-misc-ggplot2-org-files"
         :base-directory "~/public-site/org/misc/ggplot2/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/ggplot2/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-ggplot2-static"
         :base-directory "~/public-site/org/misc/ggplot2/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/ggplot2/"
         :publishing-function org-publish-attachment)
        ("website-misc-basegraphicsR-org-files"
         :base-directory "~/public-site/org/misc/basegraphicsR/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/basegraphicsR/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-basegraphicsR-static"
         :base-directory "~/public-site/org/misc/basegraphicsR/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/basegraphicsR/"
         :publishing-function org-publish-attachment)
        ("website-misc-latex-org-files"
         :base-directory "~/public-site/org/misc/latex/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/latex/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-latex-static"
         :base-directory "~/public-site/org/misc/latex/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/latex/"
         :publishing-function org-publish-attachment)
        ("website-misc-tikz-org-files"
         :base-directory "~/public-site/org/misc/tikz/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/tikz/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-tikz-static"
         :base-directory "~/public-site/org/misc/tikz/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/tikz/"
         :publishing-function org-publish-attachment)
        ("website-misc-matplotlib-org-files"
         :base-directory "~/public-site/org/misc/matplotlib/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/matplotlib/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-matplotlib-static"
         :base-directory "~/public-site/org/misc/matplotlib/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/matplotlib/"
         :publishing-function org-publish-attachment)
        ("website-misc-plantuml-org-files"
         :base-directory "~/public-site/org/misc/plantuml/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/plantuml/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-plantuml-static"
         :base-directory "~/public-site/org/misc/plantuml/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/plantuml/"
         :publishing-function org-publish-attachment)
        ("website-misc-ml-org-files"
         :base-directory "~/public-site/org/misc/ml/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/ml/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-ml-static"
         :base-directory "~/public-site/org/misc/ml/"
         :base-extension "webp\\|png\\|py\\|puml"
         :recursive t
         :publishing-directory "~/aezarebski.github.io/misc/ml/"
         :publishing-function org-publish-attachment
         :exclude "venv/")
        ("website-misc-ml-diagrams-static"
         :base-directory "~/public-site/org/misc/ml/diagrams/"
         :base-extension "png"
         :publishing-directory "~/aezarebski.github.io/misc/ml/diagrams/"
         :publishing-function org-publish-attachment)
        ("website-misc-plotnine-org-files"
         :base-directory "~/public-site/org/misc/plotnine/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/plotnine/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-plotnine-static"
         :base-directory "~/public-site/org/misc/plotnine/"
         :base-extension "png\\|jpg\\|pdf"
         :publishing-directory "~/aezarebski.github.io/misc/plotnine/"
         :publishing-function org-publish-attachment)
        ("website-misc-recipes"
         :base-directory "~/public-site/org/misc/recipes/"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/recipes/"
         :publishing-function org-html-publish-to-html)
        ("website-misc-recipes-static"
         :base-directory "~/public-site/org/misc/recipes/"
         :base-extension "png\\|css"
         :publishing-directory "~/aezarebski.github.io/misc/recipes/"
         :recursive ()
         :publishing-function org-publish-attachment)
        ("review2-org"
         :base-directory "~/Documents/bibliography/review2"
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/notes/review2"
         :recursive ()
         :publishing-function org-html-publish-to-html
         )
        ("review2-static"
         :base-directory "~/Documents/bibliography/review2"
         :base-extension "css\\|png"
         :publishing-directory "~/aezarebski.github.io/notes/review2"
         :recursive t
         :publishing-function org-publish-attachment
         )
        ("nicemacs-org-files"
         :base-directory nice-nicemacs-directory
         :base-extension "org"
         :publishing-directory "~/aezarebski.github.io/misc/nicemacs/"
         :publishing-function org-html-publish-to-html)
        ("python"
         :components ("website-misc-matplotlib-org-files"
                      "website-misc-matplotlib-static"
                      "website-misc-plotnine-org-files"
                      "website-misc-plotnine-static"))
        ("plantuml"
         :components ("website-misc-plantuml-org-files"
                      "website-misc-plantuml-static"))
        ("matplotlib"
         :components ("website-misc-matplotlib-org-files"
                      "website-misc-matplotlib-static"))
        ("ml"
         :components ("website-misc-ml-org-files"
                      "website-misc-ml-static"
                      "website-misc-ml-diagrams-static"))
        ("R"
         :components ("website-misc-basegraphicsR-org-files"
                      "website-misc-basegraphicsR-static"
                      "website-misc-ggplot2-org-files"
                      "website-misc-ggplot2-static"))
        ("review"
         :components ("review2-org"
                      "review2-static"))
        ("latex"
         :components ("website-misc-latex-org-files"
                      "website-misc-latex-static"
                      "website-misc-tikz-org-files"
                      "website-misc-tikz-static"))
        ("recipes"
         :components ("website-misc-recipes"
                      "website-misc-recipes-static"))
        ("teaching"
         :components ("website-teaching-org-files"
                      "website-teaching-static"))
        ("website"
         :components ("website-notes-org-files"
                      "website-images-static"
                      "website-lists-org-files"
                      "ml"
                      "nicemacs-org-files"
                      "recipes"
                      "review"
                      "latex"
                      "python"
                      "R"))))
;; Website/Publishing:1 ends here

;; [[file:nicemacs-v2.org::*LaTeX preview][LaTeX preview:1]]
(setq org-format-latex-options (plist-put org-format-latex-options :scale 2.0))
;; LaTeX preview:1 ends here

;; [[file:nicemacs-v2.org::*Nicemacs v2][Nicemacs v2:1]]
;; Copilot
;; =======
;;
;; To install this you need to clone the repository and a couple of
;; dependencies yourself: s, f, editorconfig and exec-path-from-shell
;; which are emacs packages and node.js.
;;
;; To install copilot server use `copilot-install-server'.
;;
;; To authorize copilot use the `copilot-login' function.
;;
;; To enable `copilot' on your buffer, use SPC t c.
;;
(use-package f
  :ensure t)
(use-package editorconfig
  :ensure t)

(use-package exec-path-from-shell
  :ensure t
  :config
  (exec-path-from-shell-initialize)
  ;; this needs to point to a node executable that works with tools like codex.
  ;; - 2026-01-29 :: v24.12.0 works
  (setq exec-path (append '("/home/aez/.nvm/versions/node/v24.12.0/bin/") exec-path)))

(use-package agent-shell
  :ensure t
  :commands agent-shell-send-region)

(nice-leader
  "a '" #'agent-shell-opencode-start-agent
  "a b r" #'agent-shell-rename-buffer
  "a m m" #'agent-shell-cycle-session-mode
  "a m s" #'agent-shell-set-session-model
  "a s r" #'agent-shell-send-region)

(use-package copilot
  :after evil-leader
  :load-path "~/.emacs.d/copilot.el/"
  :config
  (global-evil-leader-mode)
  (nice-leader "t c" 'copilot-mode)
  ;; this needs to point to a node executable that works with copilot.
  ;; - 2026-01-29 :: v20.19.0 works
  ;; (setq copilot-node-executable "~/.nvm/versions/node/v17.3.1/bin/node")
  (setq copilot-node-executable "~/.nvm/versions/node/v20.19.0/bin/node"))

(defun nice-copilot-tab ()
  "Accept the current suggestion provided by copilot."
  (interactive)
  (or (copilot-accept-completion)
      (indent-for-tab-command)))

(with-eval-after-load 'copilot
  (evil-define-key 'insert copilot-mode-map
    (kbd "<tab>") #'nice-copilot-tab))

(defun nice-copilot-by-line ()
  "Accept the current suggestion by line."
  (interactive)
  (or (copilot-accept-completion-by-line)
      (indent-for-tab-command)))

(with-eval-after-load 'copilot
  (evil-define-key 'insert copilot-mode-map
    (kbd "C-<tab>") #'nice-copilot-by-line))
;; Nicemacs v2:1 ends here

;; [[file:nicemacs-v2.org::*TRAMP][TRAMP:1]]
(defun nice-connect-brahms ()
  "Open Dired in the home directory of the brahms server."
  (interactive)
  (dired "/ssh:brahms:~"))
;; TRAMP:1 ends here

;; [[file:nicemacs-v2.org::*SQL][SQL:1]]
(use-package sql
  :ensure nil
  :config
  (setq sql-sqlite-program
        (or (executable-find "sqlite3")
            "/usr/bin/sqlite3"))
  (setq sql-sqlite-options
        '("-box" "-header")))

(with-eval-after-load 'sql
  (nice-local-leader
    :keymaps 'sql-mode-map
    "s b" #'sql-send-buffer
    "s r" #'sql-send-region))
;; SQL:1 ends here

;; [[file:nicemacs-v2.org::*Bookmarks][Bookmarks:1]]
;; NOTE the `bookmark-alist' variable is a list of files available for
;; easy access. Each entry is a cons cell where the car is the name of
;; the bookmark and the cdr is an alist containing information about
;; the bookmark: the `filename' is the only required field.
(setq bookmark-alist
      '(("emacs init" (filename . "~/.emacs.d/init.el"))
	("emacs ai" (filename . "~/nicemacs/ai/readme.org"))
        ("CIS - blueberry" (filename . "~/projects/blueberry/"))
        ("CIS - writing" (filename . "~/Documents/manuscripts/zarebski2026renewal/"))
        ("CIS - code" (filename . "~/public-site/org/misc/ml/example-2026-06-17/"))
        ("flash - linear algebra" (filename . "~/Documents/flash/anki/linear-algebra.org"))
        ("cheatsheet - spelling" (filename . "~/Documents/professional/cheatsheet-spelling.tex"))
        ("documents" (filename . "~/Documents/"))
        ("presentations" (filename . "~/Documents/presentations/"))
        ("professional" (filename . "~/Documents/professional/"))
        ("professional cv" (filename . "~/Documents/professional/cv-2.0/cv.tex"))
        ("professional funding" (filename . "~/Documents/professional/funding-grants/"))
        ("professional jobs" (filename . "~/Documents/professional/job-applications/"))
        ("professional research statement" (filename . "~/Documents/professional/research-statement/"))
        ("professional style guide: visualisation" (filename . "~/Documents/professional/visualisation/aez-style-guide.md"))
        ("website html" (filename . "~/aezarebski.github.io/"))
        ("website org" (filename . "~/public-site/org/"))
        ("website - notes - git" (filename . "~/public-site/org/notes/git-notes.org"))
        ("website - notes - latex/bibtex/jabref" (filename . "~/public-site/org/notes/latex-notes.org"))
        ("website - notes - linux" (filename . "~/public-site/org/notes/linux-notes.org"))
        ("website - notes - ml" (filename . "~/public-site/org/notes/ml-notes.org"))
        ("website - notes - org-mode" (filename . "~/public-site/org/notes/org-mode-notes.org"))
        ("website - notes - python" (filename . "~/public-site/org/notes/python-notes.org"))
        ("website - notes - R" (filename . "~/public-site/org/notes/r-notes.org"))
        ("website - notes - trials" (filename . "~/public-site/org/notes/trials-notes.org"))
        ("website - lists - books" (filename . "~/public-site/org/lists/books.org"))
        ("website - lists - movies" (filename . "~/public-site/org/lists/movies-and-series.org"))
        ("website - misc - ggplot2" (filename . "~/public-site/org/misc/ggplot2/"))
        ("website - misc - basegraphicsR" (filename . "~/public-site/org/misc/basegraphicsR/"))
        ("website - misc - matplotlib" (filename . "~/public-site/org/misc/matplotlib/"))
        ("website - misc - plantuml" (filename . "~/public-site/org/misc/plantuml/"))
        ("website ml" (filename . "~/public-site/org/misc/ml/readme.org"))
        ("projects" (filename . "~/projects/"))
        ("reading notes 2" (filename . "~/Documents/bibliography/review2/review.org"))
        ("manuscripts" (filename . "~/Documents/manuscripts/"))
        ;; ("manuscripts - genie" (filename . "~/Documents/manuscripts/bradley2026genie/"))
        ("manuscripts - phyloscope" (filename . "~/Documents/manuscripts/capobianco2026phyloscope/"))
        ;; ("derp manuscript" (filename . "~/Documents/manuscripts/zarebski202Xderp/document.tex"))
        ;; ("derp calibration study beast" (filename . "~/projects/derp-calibration-study-beast/"))
        ;; ("derp simulation" (filename . "~/projects/derp-simulation/"))
        ;; ("derp training" (filename . "~/projects/derp-training/"))
        ("bibliography - computer science" (filename . "~/Documents/bibliography/review2/review-computer-science.org"))
        ("bibliography - reading notes" (filename . "~/Documents/bibliography/review2/review.org"))
        ("bibliography - recreational" (filename . "~/Documents/bibliography/review/popular-science.tex"))
        ("bibliography - bibtex" (filename . "~/Documents/bibliography/references.bib"))
        ("bibliography - library" (filename . "~/Documents/library/index.html"))
        ("emacs nicemacs elisp" (filename . "~/nicemacs/nicemacs-v2.el"))))

(defun nice-copy-bookmark-alist ()
  "Copy the current `bookmark-alist' to the `kill-ring' in a pretty-printed format."
  (interactive)
  (let ((output (with-temp-buffer
                  (let ((print-length nil)
                        (print-level nil))
                    (pp bookmark-alist (current-buffer))
                    (buffer-string)))))
    (kill-new output)
    (message "bookmark-alist copied to kill-ring!")))

;; Bookmarks offer a way to navigate to files and directories that
;; persist across Emacs sessions. The main commands you need are:
;; `bookmark-set', `bookmark-jump' and `bookmark-bmenu-list'. There
;; are also registers https://www.gnu.org/software/emacs/manual/html_node/emacs/Registers.html
(nice-leader
  "v m a" 'nice-copy-bookmark-alist
  "v m s" 'bookmark-set
  "v m j" 'bookmark-jump
  "v m l" 'bookmark-bmenu-list)
;; Bookmarks:1 ends here

;; [[file:nicemacs-v2.org::*Emacs client][Emacs client:1]]
;; -------------------------------------------------------------------
;; Get emacs to act as my $EDITOR. This is useful when using a TUI
;; such as @openai/codex.
;;
;; Remember to add the following to your .bashrc so the terminal knows
;; which editor it should be using:
;;
;; export EDITOR="emacsclient -t -w"
;; export VISUAL="emacsclient -c"
(require 'server)
(unless (server-running-p)
  (server-start))
(nice-leader
  "f #" #'server-edit)

;; -------------------------------------------------------------------
;; Emacs client:1 ends here

;; [[file:nicemacs-v2.org::*STUFF 9][STUFF 9:1]]
;; Explore new worlds
;; ==================

;; Setting the backup directory in this way means that backup files
;; will live in `~/.emacs.d/backups/' rather than in the directory of
;; the original file.
(setq backup-directory-alist
      `(("." . ,(expand-file-name "backups/" user-emacs-directory))))

;; PlantUML
;; ========
;;
;; C-c C-c to preview the diagram
;;
;; $ java -jar </path/to/plantuml.jar> -tpng </path/to/diagram.puml>
;;
(defun nice-plantuml-export-png ()
  "Save the current PlantUML file and render it as a PNG beside it."
  (interactive)
  (unless buffer-file-name
    (user-error "Save this buffer as a PlantUML file first"))
  (let* ((source buffer-file-name)
         (default-directory (file-name-directory source))
         (png (concat (file-name-sans-extension source) ".png"))
         (log (get-buffer-create "*PlantUML export*")))
    (when (and (or (file-exists-p png) (file-symlink-p png))
               (not (yes-or-no-p
                     (format "Overwrite %s? " (file-name-nondirectory png)))))
      (user-error "PNG export cancelled"))
    (save-buffer)
    (with-current-buffer log
      (erase-buffer))
    (if (equal 0 (call-process "java" nil (list log t) nil
                               "-jar" (expand-file-name plantuml-jar-path)
                               "-tpng" source))
        (message "PlantUML export complete")
      (display-buffer log)
      (user-error "PlantUML failed. See *PlantUML export*"))))

(let ((jar "~/.emacs.d/plantuml/plantuml-1.2026.2.jar"))
  (setq org-plantuml-jar-path jar)
  (setq plantuml-jar-path jar)
  (unless (file-exists-p jar)
    (display-warning
     'plantuml
     (format "PlantUML jar not found: %s" jar)
     :warning)))

(use-package plantuml-mode
  :ensure t
  :mode
  (("\\.puml\\'" . plantuml-mode)
   ("\\.plantuml\\'" . plantuml-mode))
  :config
  (let ((plantuml-jar "~/.emacs.d/plantuml/plantuml-1.2026.2.jar"))
  (setq plantuml-default-exec-mode 'jar
        plantuml-output-type "png")

  (nice-local-leader
    :keymaps 'plantuml-mode-map
    "c" #'nice-plantuml-export-png
    "p" #'plantuml-preview)))

(add-hook 'plantuml-mode-hook
          (lambda ()
            (electric-indent-local-mode -1)))

;; TODO Work out how to browse gopher with =gopher.el=.

;; TODO Work out how to configure auth-source.

;; TODO Work out how to use mediawiki-mode to read and edit wikipedia.

;; TODO Explore running spotify through emacs
;; STUFF 9:1 ends here

;; [[file:nicemacs-v2.org::*STUFF 11][STUFF 11:1]]
;; Customization
;; =============
(message "=== REACHED END OF INIT ===")
;; There be dragons here
;; ---------------------
;; STUFF 11:1 ends here
