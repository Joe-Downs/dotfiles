;;; -*- lexical-binding: t; -*-
;;; Emacs Setup
(setq home-dotfiles-d (expand-file-name "~/git/dotfiles/"))
;; Add $HOME/git/dotfiles/emacs to the load path
(setq home-emacs-d (concat home-dotfiles-d "emacs/"))
(if (file-exists-p home-emacs-d)
    (setq load-path (append (list home-emacs-d) load-path)))

;; Set and load the custom file (custom.el) to save settings set by emacs for
;; faces, behavior, etc. custom-file must be set so Emacs knows where to save
;; the customizations and doesn't just dump them back here in .emacs.
(setq custom-file (concat home-emacs-d "custom.el"))
(load custom-file)

;; Add the themes directory to the theme load path and load the default theme.
;; Switch between jd-dark and jd-light with M-x load-theme.
(add-to-list 'custom-theme-load-path (concat home-emacs-d "themes/"))
(load-theme 'jd-dark t)

;; Enable installation of packages from MELPA (Milkypostman's Emacs Lisp Package
;; Archive). Code below taken from https://melpa.org/#/getting-started
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Comment/uncomment this line to enable/disable MELPA Stable if desired.  See
;; `package-archive-priorities` and `package-pinned-packages`. Most users will
;; not need or want to do this.
;;(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)

;; Check if ~/.emacs.d/elpa exists, if not refresh the package list
(setq home-elpa-d (expand-file-name "~/.emacs.d/elpa/"))
(if (file-directory-p home-elpa-d)
    (message "%s exists; no need to refresh packages" home-elpa-d)
  (package-refresh-contents))

;; Installs the packages in the list package-selected-packages (set above at
;; beginning of file in (custom-set-variables)). To interactively add more
;; packages to this list use M-x package-list-packages
(mapc 'package-install package-selected-packages)

;; Set and load the keybindings file (keybinds.el) for all my custom-set
;; keyboard shortcuts
(setq keybinds-file (concat home-emacs-d "keybinds.el"))
(load keybinds-file)

;; Custom-set keywords for syntax highlightling
(setq keywords-file (concat home-emacs-d "keywords.el"))
(load keywords-file)

;; Custon functions for (re-)use in things like snippets
(load (concat home-emacs-d "functions.el"))

;; Disable the menu bar
(menu-bar-mode 0)

;; Use mood-line for a simpler mode line display
(mood-line-mode 1)


;; A fill column indicator is available natively as a part of Emacs 27. If
;; running version 26 or below, instead use fill-column-indicator. Regardless of
;; which is used, both will put a vertical red bar "|" at column 81 (interior
;; width of 80).
(if (version< emacs-version "27")
    (progn
      (message "Emacs version is below 27, using fill-column-indicator")
      (add-hook 'after-change-major-mode-hook 'fci-mode)
      (setq fci-rule-column fill-column)
      (setq fci-rule-color "red"))
  (add-hook 'after-change-major-mode-hook 'display-fill-column-indicator-mode))

;; Create any and all backups/autosave files in their own, separate directories
;; This snippet of code was taken from https://stackoverflow.com/a/18330742
(defvar --backup-directory (concat user-emacs-directory "backups/"))
(if (not (file-exists-p --backup-directory))
    (make-directory --backup-directory t))
(setq backup-directory-alist `(("." . ,--backup-directory)))
(setq make-backup-files t               ; backup of a file the first time it is saved.
      backup-by-copying t               ; don't clobber symlinks
      version-control t                 ; version numbers for backup files
      delete-old-versions t             ; delete excess backup files silently
      delete-by-moving-to-trash t
      kept-old-versions 6               ; oldest versions to keep when a new numbered backup is made (default: 2)
      kept-new-versions 9               ; newest versions to keep when a new numbered backup is made (default: 2)
      auto-save-default t               ; auto-save every buffer that visits a file
      auto-save-timeout 20              ; number of seconds idle time before auto-save (default: 30)
      auto-save-interval 200            ; number of keystrokes between auto-saves (default: 300)
      )

;; Desktop Save Mode
(desktop-save-mode 1)
;; Only instantly restore 10 buffers (the reset are restored when Emacs is idle)
(setq desktop-restore-eager 10)

;;; General Editor Customization
;; auto-fill-mode
(add-hook 'text-mode-hook 'turn-on-auto-fill)

;; Use line numbers only in programming and text modes
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'text-mode-hook #'display-line-numbers-mode)

;; Enable downcase-/upcase-region
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;; Show trailing whitespace only in programming and text modes (i.e., not in
;; minibuffers)
(defun visible-whitespace () (setq show-trailing-whitespace t))
(add-hook 'prog-mode-hook 'visible-whitespace)
(add-hook 'text-mode-hook 'visible-whitespace)

;; Don't use tabs for indenting
(setq-default indent-tabs-mode nil)

;;; Package Customization
;;;; AI Stuffs
(use-package copilot-chat)

;;;; Company
;; Use company-mode (autocompletion) everywhere
(add-hook 'after-init-hook 'global-company-mode)
;; 0.5 sec delay in showing suggestions.
(setq company-idle-delay 0.5)
;; Show suggestions after entering one character.
(setq company-minimum-prefix-length 1)
;; Wrap around to the top after reaching the bottom of the suggestion list.
(setq company-selection-wrap-around t)
;; Uncomment to use tab key to cycle through suggestions. ('tng' means 'tab and go')
;;(company-tng-configure-default)

;; Initialize backends for different company-related packages AFTER company has
;; loaded, so that this variable actually exists.
(eval-after-load 'company
  '(progn
     ;;(add-to-list 'company-backends 'company-reftex-citations)
     ;;(add-to-list 'company-backends 'company-reftex-labels)
     (add-to-list 'company-backends 'company-c-headers)))

;; Show citation title/author doc panel alongside the completion dropdown
(use-package company-box
  :hook (company-mode . company-box-mode)
  :config (setq company-box-doc-enable t))

;; Turn off company-dabbrev downcasing (e.g., turning "fooBar" to "foobar")
(setq company-dabbrev-downcase nil)

;; Turn on rainbow-related modes for most programming modes
;;(add-hook 'prog-mode-hook 'rainbow-identifiers-mode)
(add-hook 'prog-mode-hook 'rainbow-delimiters-mode)

;; Load web-mode. Code below taken from https://web-mode.org/
(require 'web-mode)
(add-to-list 'auto-mode-alist '("\\.phtml\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.tpl\\.php\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.[agj]sp\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.as[cp]x\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.erb\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.mustache\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.djhtml\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.html?\\'" . web-mode))

;; Use wucuo
(setq ispell-program-name "hunspell")
(setq ispell-personal-dictionary (concat home-dotfiles-d "personal.dic"))
(add-hook 'after-change-major-mode-hook 'wucuo-start)
;;(add-hook 'text-mode-hook 'wucuo-start)

;; Use anaconda and anaconda-eldoc-mode
(add-hook 'python-mode-hook 'anaconda-mode)
(add-hook 'python-mode-hook 'anaconda-eldoc-mode)

;;; Magit Customization
;; Auto-refresh Magit status buffer after saving a file
(with-eval-after-load 'magit-mode
  (add-hook 'after-save-hook 'magit-after-save-refresh-status t))

;;; Elcord (Discord rich presence integration)
(require 'elcord)
(elcord-mode)

;;; Diredfl
(require 'diredfl)
(add-hook 'dired-mode-hook 'diredfl-mode)

;;; GNU Octave
(setq auto-mode-alist
      (cons '("\\.m$" . octave-mode) auto-mode-alist))
(add-hook 'octave-mode-hook
	  (lambda ()
            (abbrev-mode 1)
            (auto-fill-mode 1)
            (font-lock-mode 1)))

;;; Godot
(use-package gdscript-mode
  :config
  ;; gdscript-mode tests that the file exists and is executable, so looks like
  ;; we can't easily run godot via steam right now
  ;;(setq gdscript-godot-executable "steam steam://rungameid/404790")
  :bind (("C-c d" . gdscript-debug-hydra))
  )

;;; multiple-cursors
(require 'multiple-cursors)
(global-set-key (kbd "C-S-c C-S-c") 'mc/edit-lines)
(global-set-key (kbd "C->") 'mc/mark-next-like-this)
(global-set-key (kbd "C-<") 'mc/mark-previous-like-this)
(global-set-key (kbd "C-c C-<") 'mc/mark-all-like-this)

;; Assembly
;;; nasm-mode
(require 'nasm-mode)

;;; arm-mode
;;(add-to-list 'load-path "~/.emacs.d/elpa/arm-mode")
;;  (require 'arm-mode)

;;; pdf-tools
(pdf-loader-install) ; On demand loading, leads to faster startup time
;; Reload the PDF when it changes on disk (e.g., after `lsp-latex-build')
(add-hook 'pdf-view-mode-hook #'auto-revert-mode)

;;; poporg
(use-package poporg
  :config
  (setq poporg-edit-hook '(org-mode))
  (autoload 'poporg-dwim "poporg" nil t))

;;; Projectile
(require 'projectile)
(setq helm-projectile-fuzzy-match nil)
(require 'helm-projectile)
(helm-projectile-on)
(projectile-mode +1)
(define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
(setq projectile-project-search-path '("~/git/" "~/git/.dev/" "~/git/.installs" "~/git-work/" "~/git/open-mpi/"))
(setq projectile-auto-discover t)

;;; Yasnippet
(require 'yasnippet)
;; Add our own custom snippets
(setq yas-snippet-dirs (append (list (concat home-emacs-d "snippets")) (yas-snippet-dirs)))
;; Enable yas-global-mode
(yas-global-mode 1)



;;; External Configs
;; Load separate config file for helm stuffs
(setq helm-cfg-file (concat home-emacs-d "cfg-helm.el"))
(load helm-cfg-file)

;;;; Org Stuffs
(setq org-cfg-file (concat home-emacs-d "cfg-org.el"))
(load org-cfg-file)
;; Set a LaTeX packages to fix the horrible default margins
(setq org-latex-packages-alist '(("" "fullpage")))
;; Hide markup characters (e.g., *foo* would just be foo [but bold])
(setq org-hide-emphasis-markers t)

;;;; LaTeX stuffs
;; Turn off fontifying (e.g., making sub- and super-scripts smaller)
(setq tex-fontify-script nil)
(setq font-latex-fontify-script nil)

;; Turn on RefTeX so company-reftex-citations has something to complete from
;;(add-hook 'LaTeX-mode-hook 'turn-on-reftex) ; AUCTeX's LaTeX-mode
;;(add-hook 'latex-mode-hook 'turn-on-reftex) ; built-in latex-mode, just in case

;; Configure bibliography for citation autocomplete
;(setq reftex-default-bibliography '("~/refs.bib" "~/thesis.bib"))
;(setq bibtex-completion-bibliography '("~/refs.bib" "~/thesis.bib"))

;; Highlight cleveref commands like \ref & \cite. This must run from
;; TeX-mode-hook (once per buffer), not just once at startup: the keywords
;; variable font-latex-add-keywords writes to is declared with
;; `defvar-local', so setting it outside a LaTeX buffer only makes it local
;; to whatever buffer happened to be current at load time and never affects
;; the default value new LaTeX buffers pick up.
(add-hook 'TeX-mode-hook
          (lambda ()
            (font-latex-add-keywords '(("cref"      "*{")
                                        ("Cref"      "*{")
                                        ("cpageref"  "*{")
                                        ("labelcref" "{"))
                                      'reference)))

;;;; LSP Configs
(use-package lsp-latex
  :init
  ;; Add ~/.cargo/bin to the exec path (texlab is often installed via cargo)
  (setq cargo-bin-d (expand-file-name "~/.cargo/bin/"))
  (setq exec-path (append (list cargo-bin-d) exec-path))
  :hook ((tex-mode    . lsp)
         (latex-mode  . lsp)
         (LaTeX-mode  . lsp)
         (bibtex-mode . lsp))
  :bind (:map LaTeX-mode-map
              :package latex
              ("C-c C-g" . lsp-latex-forward-search)
              ("C-c C-c" . lsp-latex-build))
  :config
  ;; texlab only treats \ref and \eqref as "reference" commands out of the
  ;; box, so cleveref's \cref/\Cref etc. get no completion or go-to-definition
  ;; support unless we register them explicitly. Include ref/eqref too, in
  ;; case this list overrides texlab's built-ins rather than extending them.
  (setq lsp-latex-experimental-label-reference-commands
        '("ref" "eqref" "cref" "Cref" "labelcref" "vref" "Vref" "autoref"))
  (setq lsp-latex-experimental-label-reference-range-commands
        '("crefrange" "Crefrange"))

  ;; View PDFs inside Emacs via pdf-tools, synced with SyncTeX.
  ;; `lsp-latex-build' already passes -synctex=1 to latexmk by default, so we
  ;; just need forward search (TeX -> PDF, C-c C-g) to hand off to pdf-tools
  ;; via emacsclient. Backward search (PDF -> TeX) works out of the box via
  ;; pdf-tools itself: double-click or C-mouse-1 on a line in the PDF buffer.
  (server-start)
  (setq lsp-latex-build-forward-search-after t) ; forward-search automatically after building
  (setq lsp-latex-forward-search-executable "emacsclient")
  (setq lsp-latex-forward-search-args
        '("--eval"
          "(lsp-latex-forward-search-with-pdf-tools \"%f\" \"%p\" \"%l\")")))

(use-package lsp-mode
  :hook ((c-mode          ; clangd
          c++-mode        ; clangd
          c-or-c++-mode   ; clangd
          java-mode       ; eclipse-jdtls
          js-mode         ; ts-ls (tsserver wrapper)
          js-jsx-mode     ; ts-ls (tsserver wrapper)
          typescript-mode ; ts-ls (tsserver wrapper)
          python-mode     ; pyright
          web-mode        ; ts-ls/HTML/CSS
          haskell-mode    ; haskell-language-server
          ) . lsp-deferred)
  :commands lsp
  :config
  (setq lsp-auto-guess-root nil)
  (setq lsp-log-io nil)
  (setq lsp-restart 'auto-restart)
  ;; (setq lsp-enable-symbol-highlighting nil)
  (setq lsp-enable-on-type-formatting nil)
  ;; Always ask the server for completions instead of re-filtering a cached
  ;; list. The cache is keyed on buffer position and only cleared when a
  ;; candidate is actually inserted, so aborting a popup (e.g. inside
  ;; \cite{}) leaves a stale list behind that hides keys added to refs.bib
  ;; later.
  (setq lsp-completion-no-cache t)
  (setq lsp-eldoc-enable-hover t)
  ;; (setq lsp-signature-auto-activate t)
  ;; (setq lsp-signature-render-documentation nil)
  ;; (setq lsp-eldoc-hook nil)
  ;; (setq lsp-modeline-code-actions-enable nil)
  ;; (setq lsp-modeline-diagnostics-enable nil)
  (setq lsp-headerline-breadcrumb-enable nil)
  (setq lsp-semantic-tokens-enable nil)
  (setq lsp-enable-folding nil)
  (setq lsp-enable-imenu nil)
  (setq lsp-enable-snippet nil)
  (setq read-process-output-max (* 1024 1024)) ;; 1MB
  (setq lsp-idle-delay 0.5))

(use-package lsp-ui
  :after lsp-mode
  :config
  (setq lsp-ui-sideline-enable nil
        lsp-ui-doc-enable t
        lsp-ui-doc-show-with-cursor t))

(use-package lsp-java
  :after lsp)

(use-package lsp-julia
  :config (setq lsp-julia-default-environment "~/.julia/environments/v1.7")
  :hook (julia-mode . (lambda () require 'lsp-julia)))

(use-package lsp-pyright
  :hook (python-mode . (lambda () (require 'lsp-pyright)))
  :init (when (executable-find "python3")
          (setq lsp-pyright-python-executable-cmd "python3")))

(use-package python-docstring
  :hook (python-mode . python-docstring-mode))

;; Ligatures
(use-package ligature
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
                          "{|"  "[|"  "]#"  "(*"  "}#"  "$>"  "^="
                          ;; Miracode
                          "TODO:" "NOTE:"))
  ;; Enables ligature checks globally in all buffers. You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))

;; zotxt
(use-package zotxt
  :hook (org-mode . org-zotxt-mode)
 )

(defun jd/reformat-package-selected-packages ()
  "Reformat package-selected-packages in custom-file with one package per line."
  (when (and (boundp 'custom-file) custom-file (file-exists-p custom-file))
    (with-current-buffer (find-file-noselect custom-file)
      (save-excursion
        (goto-char (point-min))
        (when (search-forward "'(package-selected-packages" nil t)
          (search-backward "'(package-selected-packages")
          (let* ((start (point))
                 (col (current-column))
                 ;; '(package-selected-packages '(pkg...)) reads as
                 ;; (quote (package-selected-packages (quote (pkg...))))
                 (entry (read (current-buffer)))
                 (end (point))
                 (packages (sort (copy-sequence (cadr (cadr (cadr entry))))
                                 (lambda (a b) (string< (symbol-name a)
                                                        (symbol-name b)))))
                 (list-indent (make-string (+ col 2) ?\s))
                 (pkg-indent (make-string (+ col 4) ?\s)))
            (delete-region start end)
            (insert (format "'(package-selected-packages\n%s'(%s))"
                            list-indent
                            (mapconcat #'symbol-name packages
                                       (concat "\n" pkg-indent)))))))
      (save-buffer))))

(advice-add 'custom-save-all :after #'jd/reformat-package-selected-packages)
