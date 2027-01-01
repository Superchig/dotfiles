;;; ...  -*- lexical-binding: t -*-

;; Use M-\ to do `delete-horizontal-space'.

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Install use-package support
(elpaca elpaca-use-package
  ;; Enable use-package :ensure support for Elpaca.
  (elpaca-use-package-mode))

(menu-bar-mode -1)
(tool-bar-mode -1)
;; (toggle-scroll-bar -1)
(blink-cursor-mode -1)

(add-to-list 'default-frame-alist
             '(vertical-scroll-bars . nil))

(global-display-line-numbers-mode 1)
(electric-pair-mode 1)

(recentf-mode 1)

(setq ring-bell-function 'ignore)

(setq mac-command-modifier 'meta)

(setq scroll-conservatively 10000)
(setq scroll-step 1)

(setq inhibit-startup-screen t)

(setq make-backup-files nil)

(defun edit-init-el ()
  (interactive)
  (find-file "~/.emacs.d/init.el"))

(keymap-global-set "C-c i" #'edit-init-el)
(keymap-global-set "<f12>" #'edit-init-el)

(when (eq system-type 'gnu/linux)
  (normal-erase-is-backspace-mode 't))

(setq Info-default-directory-list '("~/.emacs.d/info"))

(use-package org
  :config
  (setq org-default-notes-file (concat org-directory "/notes.org"))
  (setq org-agenda-files (list (concat org-directory "/agenda/")
			       org-default-notes-file)))

(use-package info
  :config
  (progn
    (keymap-set Info-mode-map "b" #'Info-history-back)
    (keymap-set Info-mode-map "f" #'Info-history-forward)))

(use-package project
  :config
  (setq project-switch-commands #'project-find-dir))

(keymap-global-set "C-c c" 'org-capture)

;; (ido-mode 1)

(defun insert-available-fonts ()
  "Insert a list of available fonts after the cursor, starting with a newline."
  (interactive)
  (let ((sorted-fonts (seq-uniq (sort
				 (font-family-list)
				 #'string<))))
    (insert "\n")
    (dolist (font sorted-fonts)
      (insert font)
      (insert "\n"))))

(defvar my-monospace-font
  ;; On macOS, you can also use change Emacs' font rendering with:
  ;; `defaults write org.gnu.Emacs AppleFontSmoothing -int 0'
  ;; `defaults delete org.gnu.Emacs AppleFontSmoothing'
  ;; Remember to restart
  (cond
   ;; ((eq system-type 'darwin) "MesloLGM Nerd Font Mono 14")
   ((eq system-type 'darwin) "PragmataProComfy Mono 16")
   ((eq system-type 'gnu/linux) "Iosevka Nerd Font Mono 12")))

(set-frame-font my-monospace-font)

(setq scroll-preserve-screen-position t)
(setq help-window-select t)
(setq custom-safe-themes t)

(add-hook 'prog-mode-hook 'hl-line-mode)
(add-hook 'text-mode-hook 'hl-line-mode)
(add-hook 'text-mode-hook 'auto-fill-mode)

(keymap-set help-mode-map "b" 'help-go-back)
(keymap-set help-mode-map "f" 'help-go-forward)

(defun my/term-mode-hook ()
  (display-line-numbers-mode -1)
  (hl-line-mode -1))
(add-hook 'term-mode-hook 'my/term-mode-hook)

;; (defun install-straight-el ()
;;   (interactive)
;;   (defvar bootstrap-version)
;;   (let ((bootstrap-file
;; 	 (expand-file-name
;;           "straight/repos/straight.el/bootstrap.el"
;;           (or (bound-and-true-p straight-base-dir)
;;               user-emacs-directory)))
;; 	(bootstrap-version 7))
;;     (unless (file-exists-p bootstrap-file)
;;       (with-current-buffer
;;           (url-retrieve-synchronously
;;            "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
;;            'silent 'inhibit-cookies)
;; 	(goto-char (point-max))
;; 	(eval-print-last-sexp)))
;;     (load bootstrap-file nil 'nomessage)))

;; (install-straight-el)
;; (setq straight-use-package-by-default t)

(use-package doom-themes
  :ensure t
  :config

  (defun disable-all-themes ()
    "Load all currently loaded themes."
    (interactive)
    (dolist (theme custom-enabled-themes)
      (disable-theme theme)))

  (defun switch-theme (theme)
    "Disable all existing themes and then load a new theme."
    (interactive
     (list
      (intern (completing-read "Load custom theme: "
                               (mapcar #'symbol-name
				       (custom-available-themes))))))
    (disable-all-themes)
    (load-theme theme t))

  (defvar my-emacs-theme
    (cond ((eq system-type 'darwin) 'modus-vivendi-tinted)
	  ((eq system-type 'gnu/linux) 'doom-one)))

  (defvar my-emacs-evil-theme 'doom-badger)

  (load-theme my-emacs-theme))

(use-package which-key
  :ensure t
  :config
  (setq which-key-idle-delay 0.5)
  (which-key-mode))

;; This and related packages described in:
;; https://www.reddit.com/r/emacs/comments/117zdnu/what_are_the_benefits_of_vertico_over_helm_or_ivy/

(use-package compat
  :ensure t)

;; Show completion options vertically in minibuffer
(use-package vertico
  :ensure t
  :after compat
  :config
  (vertico-mode))

;; Allows for easier searching in minibuffer and in completions
(use-package orderless
  :ensure t
  :after compat
  :config
  (setq completion-styles '(orderless basic))
  (setq completion-category-overrides '((file (styles partial-completion))))
  (setq completion-pcm-leading-wildcard t))

;; Show annotations alongside minibuffer options and completions
(use-package marginalia
  :ensure t
  :after compat
  ;; Bind `marginalia-cycle' locally in the minibuffer. To make the
  ;; binding available in the *Completions* buffer, add it to the
  ;; `completion-list-mode-map'.
  :bind (:map minibuffer-local-map
	      ("M-A" . marginalia-cycle)
	      :map completion-list-mode-map
	      ("M-A" . marginalia-cycle))
  :init
  ;; Marginalia must be activated in the :init section of use-package
  ;; such that the mode gets enabled right away. Note that this forces
  ;; loading the package.
  (marginalia-mode))

;; Provide a bunch of handy commands to provide better interactive
;; search and navigation functionality
(use-package consult
  :ensure t
  :after compat
  :config

  (keymap-global-set "C-x b" #'consult-buffer)
  (keymap-global-set "M-g g" #'consult-goto-line)
  (keymap-global-set "M-g M-g" #'consult-goto-line)
  
  (setq completion-in-region-function #'consult-completion-in-region))

;; Until (if) I figure out how to configure Corfu, I'll stick with
;; company, which has nice defaults.
(use-package company
  :ensure t
  :config
  (add-hook 'prog-mode-hook #'company-mode))

(use-package ace-window
  :ensure t
  :config
  (keymap-global-set "M-o" 'ace-window))

(use-package keycast
  :ensure t
  :config
  (keycast-tab-bar-mode 1))

(use-package transient
  :ensure t)

(use-package magit
  :ensure t
  :after transient
  :config
  (transient-bind-q-to-quit))

(use-package forge
  :ensure t
  :after magit cond-let)

(use-package git-gutter
  :ensure t
  :config
  (global-git-gutter-mode t))

(use-package rainbow-delimiters
  :ensure t
  :config
  (add-hook 'prog-mode-hook #'rainbow-delimiters-mode))

(use-package paredit
  :ensure t
  :config
  (add-hook 'lisp-mode-hook 'enable-paredit-mode)
  (add-hook 'emacs-lisp-mode-hook 'enable-paredit-mode)
  (add-hook 'scheme-mode-hook 'enable-paredit-mode)
  (add-hook 'clojure-mode-hook 'enable-paredit-mode)
  
  (keymap-set paredit-mode-map "C-<left>" 'paredit-backward-slurp-sexp)
  (keymap-set paredit-mode-map "C-<right>" 'paredit-forward-slurp-sexp)
  (keymap-set paredit-mode-map "C-M-<left>" 'paredit-backward-barf-sexp)
  (keymap-set paredit-mode-map "C-M-<right>" 'paredit-forward-barf-sexp))

(use-package sly
  :ensure t
  :config

  (add-to-list 'exec-path
	       (format "%s/.roswell/bin" (getenv "HOME")))

  (defun add-to-path (dir)
    (add-to-list 'exec-path dir)
    (setenv "PATH"
	    (format "%s:%s" (getenv "PATH") dir)))

  (when (eq system-type 'darwin)
    (add-to-path "/opt/homebrew/bin"))
  
  (defun my/sly-save-and-compile ()
    (interactive)
    (save-buffer)
    (sly-compile-defun))
  
  ;; (keymap-set sly-editing-mode-map "C-c C-c" 'my/sly-save-and-compile)
  (when (locate-file "sbcl" exec-path)
    (add-to-list 'sly-lisp-implementations
		 '(sbcl ("sbcl"))))
  (when (locate-file "qlot" exec-path)
    (add-to-list 'sly-lisp-implementations
		 '(qlot-ros-sbcl ("qlot" "exec" "ros" "run" "--" "--dynamic-space-size" "4Gb"))))
  
  (setq sly-description-autofocus t)
  (setq common-lisp-hyperspec-root
	;; (format "file://%s/Documents/programming/scheme/common-lisp/HyperSpec/" (getenv "HOME")))
	"http://localhost:8000/"))

(use-package sly-asdf
  :ensure t
  :after sly
  :config
  (add-to-list 'sly-contribs 'sly-asdf))

(use-package geiser
  :ensure t)

(use-package geiser-guile
  :ensure t
  :after geiser)

(use-package geiser-chez
  :ensure t
  :after geiser)

(use-package geiser-hoot
  :ensure (:host "codeberg.org" :repo "spritely/geiser-hoot")
  :after geiser)

(use-package sicp
  :ensure t)

(use-package racket-mode
  :ensure t
  :config
  (use-package paredit
    :defer t
    :config
    (add-hook 'racket-mode-hook #'enable-paredit-mode)))

(use-package cider
  :ensure t)

(use-package elfeed
  :ensure t
  :config

  ;; - `s' to search
  ;; - `+' to add a tag
  ;; - `r' to mark read
  
  ;; https://campaignwiki.org/osr/
  ;; https://rootr.ing/
  ;; https://www.newskeeper.io/tools/youtube-rss
  (setq elfeed-feeds
	'(("https://beyondfomalhaut.blogspot.com/feeds/posts/default" right-wing osr)
	  ("https://arbiterofworlds.substack.com/feed" right-wing osr)

	  ("https://alldeadgenerations.blogspot.com/feeds/posts/default" left-wing osr)
	  ("https://www.bastionland.com/rss.xml" left-wing osr)
	  ("https://widdershinswanderings.bearblog.dev/feed/" left-wing osr)
	  ("https://www.prismaticwasteland.com/?format=rss" left-wing osr)

	  ("https://goblinpunch.blogspot.com/feeds/posts/default" osr)
	  ("https://grognardia.blogspot.com/feeds/posts/default" osr)
	  ("https://dreamingdragonslayer.wordpress.com/feed" osr)

 	  ("https://www.peoplespolicyproject.org/feed/" politics left-wing)
	  ("https://jacobin.com/feed" politics left-wing)
	  ("https://www.theupandup.us/feed" politics left-wing)
	  ("https://www.slowboring.com/feed" politics left-wing)
	  ("https://www.theargumentmag.com/feed" politics left-wing)
	  ("https://www.vox.com/rss/index.xml" politics left-wing)
	  
	  ("https://www.richardhanania.com/feed" politics right-wing)

	  ("https://garymarcus.substack.com/feed.xml" ai)
	  ("https://idiallo.com/feed.rss" ai)))

  ;; (set-face-font 'shr-text my-monospace-font)
  ;; (set-face-font 'shr-h3 "Times New Roman")

  (setq browse-url-browser-function 'browse-url-generic)
  (setq browse-url-generic-program (cond ((eq system-type 'darwin) "waterfox")
					 ((eq system-type 'gnu/linux) "firefox")))

  (keymap-set elfeed-search-mode-map "<return>" 'my-elfeed-open-html-in-browser)
  (keymap-set elfeed-search-mode-map "C-<return>" 'elfeed-search-show-entry)

  (setq elfeed-db-directory "~/quasi-Ventoy/elfeed/")

  ;; The filter should by default hide read posts, paid posts, and podcasts
  ;; You can add a filter for specific podcasts e.g., via "=arbiter"
  ;; You can add a tag to an article by pressing "+"
  (setq elfeed-search-filter "-paid -podcast +unread")

  (defvar my-elfeed-temporary-files nil)

  (defun my-elfeed-rm-temporary-files ()
    (interactive)
    "Remove all temporary files described in `my-elfeed-temporary-files'"
    (while-let ((file (pop my-elfeed-temporary-files)))
      (delete-file file)))

  (defun my-elfeed-html-template (body title)
    (concat
     "<!DOCTYPE html>"
     "<html lang=\"en-US\">"
     
     "<head>"
     "<meta charset=\"utf-8\" />"
     "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
     "<title>"
     title
     "</title>"
     "
<style>
body {
  max-width: 80ch;
  margin-left: auto;
  margin-right: auto;

  // line-height: 1.5rem;
}
</style>
"
     "</head>"

     "<body>"
     body
     "</body>"
     
     "</html>"))

  (add-hook 'kill-emacs-hook 'my-elfeed-rm-temporary-files)

  (defun my-elfeed-open-html-in-browser (entry)
    "Open this Elfeed HTML article in your browser."
    (interactive (list (elfeed-search-selected :ignore-region)))
    (when (elfeed-entry-p entry)
      (with-temp-buffer	
	(let* ((sha (elfeed-ref-id (elfeed-entry-content entry)))
	       (first-two (substring sha 0 2))
	       (html-body (elfeed-slurp
			   (concat elfeed-db-directory "data/" first-two "/" sha)))
	       (_ (insert (my-elfeed-html-template html-body
						   (elfeed-entry-title entry))))
	       (tmp-file-name
		(make-temp-file "article" nil ".html" (buffer-string)))
	       (_ (add-to-list 'my-elfeed-temporary-files tmp-file-name))
	       (_ (browse-url tmp-file-name))))))))

(use-package evil
  :ensure t
  :after doom-themes
  :config

  (add-hook 'evil-mode-hook 'my-evil-mode-hook)

  (defun my-evil-mode-hook ()
    (dolist (theme custom-enabled-themes)
      (disable-theme theme))
    (if evil-mode
	(load-theme my-emacs-evil-theme t)
      (load-theme my-emacs-theme t)))

  (defun enable-evil-mode ()
    (interactive)
    (evil-mode 1))

  (defun disable-evil-mode ()
    (interactive)
    (evil-mode -1))
  
  (keymap-global-set "C-c v" 'enable-evil-mode)   
  (keymap-global-set "C-c e" 'disable-evil-mode)

  (global-set-key (kbd "C-v") #'evil-scroll-down)
  (global-set-key (kbd "M-v") #'evil-scroll-up))

(use-package ghostel
  :ensure t
  :config
  (if (eq system-type 'darwin)
      (setq ghostel-shell (executable-find "fish"))))

(use-package plz
  :ensure t)

(defun search-elpaca-packages-doc ()
  "Search Elpaca packages for README files."
  (interactive)
  (let* ((sources-dir (cl-concatenate 'string
				      (getenv "HOME")
				      "/dotfiles/stow/emacs/.emacs.d/elpaca/sources/"))
	 (package-dirs (seq-filter (lambda (filename)
				     (file-directory-p (cl-concatenate 'string sources-dir filename)))
				   (directory-files sources-dir)))
	 (package (completing-read "Elpaca package:" package-dirs))
	 (package-path (cl-concatenate 'string sources-dir package))
	 (readme-files (seq-filter (lambda (filename)
				     (string-prefix-p "README" filename 't))
				   (directory-files package-path)))
	 (first-readme-file (car readme-files)))
    (if first-readme-file
	(find-file (cl-concatenate 'string package-path "/" first-readme-file))
      (message "Unable to find README file for package."))))

(global-set-key (kbd "C-x C-b") 'ibuffer)

;; (add-hook 'prog-mode-hook
;; 	  (lambda ()
;; 	    (setq require-final-newline t)))
