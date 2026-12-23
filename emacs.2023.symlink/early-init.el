;; -*- lexical-binding: t; -*-

(message "start of early-init.el")

(defun md/dotfiles-get-path (path)
  "Lookup files that are in my dotfiles directory"
  (concat
   (or (getenv "DOTFILES")
       "/f/dotfiles")
   "/"
   path))

(defun md/emacs-get-path (path)
  "Lookup files that are in the emacs user directory"
  (concat user-emacs-directory path))

(declare-function org-babel-tangle "ob-tangle")
(declare-function f-touch "f")

(defun md/dotfiles-compile ()
  "Use org-babel-tangle to create init.el and byte-compile it."
  (interactive)
  (find-file (md/emacs-get-path "init.org"))
  (setq-local org-confirm-babel-evaluate nil)
  (org-babel-tangle nil "init.el")
  (byte-recompile-directory (md/emacs-get-path "vendor") 0)
  (byte-compile-file (md/emacs-get-path "init.el")))

(defun md/dotfiles-compile-early ()
  "Use org-babel-tangle to create early-init.el and byte-compile it."
  (interactive)
  (find-file (md/emacs-get-path "early-init.org"))
  (setq-local org-confirm-babel-evaluate nil)
  (org-babel-tangle nil "early-init.el")
  (byte-compile-file (md/emacs-get-path "early-init.el")))

(defun md/dotfiles-compile-all ()
  (interactive)
  (md/dotfiles-compile-early)
  (md/dotfiles-compile))

(setq gc-cons-threshold (* 512 1024 1024))
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 32 1024 1024))))

(setq package-enable-at-startup nil)

(defun md/exwm-file-enable ()
  "If this file exists, my .xinitrc will load exwm instead of i3."
  (interactive)
  (f-touch "~/.exwm-enabled")
  (message "exwm file touched"))

(defun md/exwm-file-disable ()
  "If this file exists, my .xinitrc will load exwm instead of i3.
Calling this will delete the file, causing i3 to load next time."
  (interactive)
  (delete-file "~/.exwm-enabled")
  (message "exwm file deleted"))

(defun md/exwm-enabled ()
  (file-exists-p "~/.exwm-enabled"))

(defun md/set-default-font ()
	(interactive)
	(set-face-attribute 'default nil
					:height 180
					:family "Inconsolata")
	(setq-default line-spacing 0.2)
	(run-hooks 'after-setting-font-hook 'after-setting-font-hooks))

(md/set-default-font)

;; Want this to apply to first buffer - a very basic modeline
(setq-default
 mode-line-format
 '("    %b"
   (:eval (let ((p (and (fboundp 'project-current) (project-current))))
            (when p
              (format " [%s]" (project-name (project-current))))))))

(message "end of early-init.el")
