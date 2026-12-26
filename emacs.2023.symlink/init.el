;; -*- lexical-binding: t; no-native-compile: t; -*-

(defun md/terminal-daemon-p ()
  "Return non-nil if this Emacs instance is the terminal-only daemon."
  (equal (daemonp) "term"))

(defvar exwm-randr-workspace-monitor-plist)

(declare-function exwm-randr-enable "exwm-randr")
(declare-function exwm-workspace-rename-buffer "exwm-workspace")
(declare-function eglot-current-server "eglot")
(declare-function eglot-format-buffer "eglot")
(declare-function eglot-managed-p "eglot")
(declare-function eglot-uri-to-path "eglot")
(declare-function eglot--TextDocumentPositionParams "eglot")
(declare-function eglot--hover-info "eglot")
(declare-function eglot--lsp-position-to-point "eglot")
(declare-function jsonrpc-request "jsonrpc")
(declare-function jsonrpc--log-event "jsonrpc")
(declare-function ghostel-send-key "ghostel")
(declare-function ghostel-send-string "ghostel")
(declare-function global-git-commit-mode "git-commit")
(declare-function gptel-request "gptel")
(declare-function gptel-prompt-prefix-string "gptel")
(declare-function gptel-response-prefix-string "gptel")
(declare-function gptel-context-remove-all "gptel-context")
(declare-function gptel-make-openai "gptel-openai")
(declare-function gptel-context--add-region "gptel-context")
(declare-function markdown-syntax-propertize "markdown-mode")
(declare-function markdown-syntax-propertize-extend-region "markdown-mode")
(declare-function markdown-font-lock-extend-region-function "markdown-mode")
(declare-function markdown-fontify-code-block-natively "markdown-mode")
(declare-function LaTeX-narrow-to-environment "latex")
(declare-function restclient-narrow-to-current "restclient")
(declare-function md/eglot-helpful-mode "init")
(declare-function md/eglot-get-hover-info "init")
(declare-function md/eglot-get-full-definition "init")
(declare-function md/find-symbol-in-external-file "init")
(declare-function md/find-symbol-in-symbols "init")
(declare-function md/eglot--fetch-code-snippet "init")

(define-prefix-command 'md/leader-map)

(defun md/maybe-native-compile-and-load (path loadp)
  "If a file exists and Emacs has the native compilation feature enabled,
use it to compile the file"
  (if (and path (file-exists-p path))
      (progn
        (when loadp
          (load-file path))
        (when (fboundp 'native-compile-async)
          (native-compile-async path t)))
    (message "Cannot load-file, doesn't exist: %s" path)))

(defun md/dotfiles-edit-init ()
  "Jump to my my init.org"
  (interactive)
  (find-file (md/emacs-get-path "init.org")))

(require 'bind-key)
(bind-key "ve" 'md/dotfiles-edit-init md/leader-map)
(bind-key "vc" 'md/dotfiles-compile-all md/leader-map)  ;; Defined in early-init file

(defun md/exwm-display-one ()
  "If monitor is connected, only use that. Otherwise, only use the main display."
  (interactive)
  (let ((xrandr-output-regexp "\n\\([^ ]+\\) connected ")
        default-output)
    (with-temp-buffer
      (call-process "xrandr" nil t nil)
      (goto-char (point-min))
      (re-search-forward xrandr-output-regexp nil 'noerror)
      (setq default-output (match-string 1))
      (forward-line)
      (if (not (re-search-forward xrandr-output-regexp nil 'noerror))
          (call-process "xrandr" nil nil nil "--output" default-output "--auto")
        (call-process
         "xrandr" nil nil nil
         "--output" (match-string 1) "--mode"
         (completing-read "Resolution: " '("2048x1080" "1920x1080" "2560x1440"))
         "--primary"
         "--output" default-output "--off")
        (setq exwm-randr-workspace-monitor-plist (list 0 (match-string 1)))))))

(defun md/exwm-display-mirror ()
  "Mirror display"
  (interactive)
  (let ((xrandr-output-regexp "\n\\([^ ]+\\) connected ")
        default-output)
    (with-temp-buffer
      (call-process "xrandr" nil t nil)
      (goto-char (point-min))
      (re-search-forward xrandr-output-regexp nil 'noerror)
      (setq default-output (match-string 1))
      (forward-line)
      (if (not (re-search-forward xrandr-output-regexp nil 'noerror))
          (call-process "xrandr" nil nil nil "--output" default-output "--auto")
        (call-process
         "xrandr" nil nil nil
         "--output" default-output "--auto" "--primary"
         "--output" (match-string 1) "--auto" "--same-as" default-output)
        (setq exwm-randr-workspace-monitor-plist (list 0 default-output))))))

;; Don't scan every package for edits at startup. Edits saved inside Emacs are
;; still noticed; after editing a package elsewhere, run
;; `M-x straight-rebuild-package'.
(setq straight-check-for-modifications '(check-on-save find-when-checking))

(defvar straight-bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (straight-bootstrap-version 6))
  ;; (unless (file-exists-p bootstrap-file)
  ;;   (with-current-buffer
  ;;       (url-retrieve-synchronously
  ;;        "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
  ;;        'silent 'inhibit-cookies)
  ;;     (goto-char (point-max))
  ;;     (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Equivalent of using :straight t with use-package
(setq straight-use-package-by-default t)

;; Use the Org bundled with Emacs. This must come before anything that depends on
;; org, or straight installs its own copy.
(straight-use-package '(org :type built-in))
;; Likewise for eglot and its dependencies. consult-eglot depends on eglot, and the
;; copies straight would clone are older than Emacs's and clash with them.
(dolist (package '(project xref eglot flymake jsonrpc eldoc external-completion seq))
  (straight-register-package `(,package :type built-in)))

(straight-use-package '(use-package :type built-in))
(straight-use-package '(bind-key :type built-in))

;; Needed by magit and transient. straight's recipe repositories either lack these
;; or point somewhere that no longer exists.
(straight-use-package '(cond-let :type git :host github :repo "tarsius/cond-let"))
(straight-use-package '(llama :type git :host github :repo "tarsius/llama"))

;; git-commit is part of magit, but the recipe repositories still treat it as a
;; separate package and leave it out of magit's files.
(straight-use-package '(magit :type git :host github :repo "magit/magit"
                              :files ("lisp/magit*.el" "lisp/git-*.el" "docs/magit.texi"
                                      (:exclude "lisp/magit-section.el"))))

(use-package use-package
  :custom
  (use-package-verbose t)
  (use-package-minimum-reported-time 0.001)

  :config
  ;; This must come before :defer, or a deferred package gets no keys until it loads
  (setq use-package-keywords
        (use-package-list-insert :md/bind use-package-keywords :defer))

  (defun use-package-normalize/:md/bind (_name _keyword args)
    "Custom use-package keyword :md/bind.
I use this to provide something similar to `:bind', but with two
additional features that I miss from the default implementation:

1. Integration with `evil-define-key', so I can extend the keymap
   declaration to specify one or more evil states that the binding
   should apply to.

2. The ability to detect keymaps that aren't defined as prefix
   commands. This allows me to define a binding to a keymap
   variable, eg. maybe I want \"<leader>h\" to trigger `help-map'.
   This fails using the default `:bind', meaning that I have to fall
   back to calling `bind-key' manually if I want to assign a prefix.

The expected form is slightly different to `bind':

((:map (KEYMAP . STATE) (KEY . FUNC) (KEY . FUNC) ...)
 (:map (KEYMAP . STATE) (KEY . FUNC) (KEY . FUNC) ...) ...)

STATE is the evil state. It can be nil or omitted entirely. If given,
it should be an argument suitable for passing to `evil-define-key' --
meaning a symbol like `normal', or a list like (normal insert)."
    (setq args (car args))
    (unless (listp args)
      (use-package-error ":md/bind expects ((:map (MAP . STATE) (KEY . FUNC) ..) ..)"))
    (dolist (def args args)
      (unless (and (eq (car def) :map)
                   (consp (cdr def))
                   (listp (cddr def)))
        (use-package-error ":md/bind expects ((:map (MAP . STATE) (KEY . FUNC) ..) ..)"))))

  (defun use-package-handler/:md/bind (name _keyword args rest state)
    "Handler for the `:md/bind' use-package extension.
See `use-package-normalize/:md/bind' for full docs."
    (let ((body (use-package-process-keywords name rest
                  (use-package-plist-delete state :md/bind))))
      (let ((bindings-by-map
             (mapcar
              (lambda (entry)
                (let ((keymap (car (cadr entry)))
                      (state (cdr (cadr entry))))
                  (list
                   keymap
                   state
                   (mapcar
                    (lambda (binding)
                      (let ((key (car binding))
                            (val (if (and (boundp (cdr binding)) (keymapp (symbol-value (cdr binding))))
                                     ;; Keymaps need to be vars without quotes
                                     (cdr binding)
                                   ;; But functions need to be quoted symbols
                                   `(quote ,(cdr binding)))))
                        ;; When state is provided, use evil-define-key. Otherwise fall back to bind-key.
                        (if state
                            `(evil-define-key ',state ,keymap (kbd ,key) ,val)
                          `(bind-key ,key ,val ,keymap))))
                    (cddr entry)))))
              args)))
        (use-package-concat
         ;; Bind straight away if the keymap already exists, eg. the leader map,
         ;; so that keys work before a deferred package has loaded.
         (mapcar (pcase-lambda (`(,keymap ,state ,forms))
                   `(when (and (boundp ',keymap) ,(if state '(featurep 'evil) t))
                      ,@forms))
                 bindings-by-map)
         body
         ;; Bind after the package and its :config, so these take precedence
         (mapcar (pcase-lambda (`(,_ ,_ ,forms))
                   `(with-eval-after-load ',name ,@forms))
                 bindings-by-map))))))

;; TODO: erroring on start, must be wrong format.
;;(add-to-list
;; 'straight-recipe-repositories
;; '(melpa-stable . "https://stable.melpa.org/packages/")
;; t)

(use-package exec-path-from-shell
  :straight nil
  :load-path "vendor/exec-path-from-shell"
  :if (memq window-system '(mac ns))
  :demand t
  :config
  ;; Define vars to inherit beyond the default PATH and MANPATH
  (setq exec-path-from-shell-variables
        '("DOTFILES"
          "MANPATH"
          "PATH"))
  (exec-path-from-shell-initialize))

(use-package s
  :straight (:host github :repo "magnars/s.el"))

(use-package f :demand t)

(use-package exwm
  :disabled t
  :if (md/exwm-enabled)
  :after (evil)
  :demand t
  :init
  ;; Required for sane bindings
  (evil-set-initial-state 'exwm-mode 'emacs)

  ;; Hooks for class and title, adapted from docs.
  ;;
  ;; All buffers created in EXWM mode are named "*EXWM*". You may want to
  ;; change it in `exwm-update-class-hook' and `exwm-update-title-hook', which
  ;; are run when a new X window class name or title is available.  Here's
  ;; some advice on this topic:
  ;; + Always use `exwm-workspace-rename-buffer` to avoid naming conflict.
  ;; + For applications with multiple windows (e.g. GIMP), the class names of
  ;;  all windows are probably the same.  Using window titles for them makes
  ;;  more sense.
  ;; In the following example, we use class names for all windows expect for
  ;; Java applications and GIMP.

  (defun md/exwm-rename-buffer-by-class ()
    (unless (or (string-prefix-p "sun-awt-X11-" exwm-instance-name)
                (string= "gimp" exwm-instance-name))
      (exwm-workspace-rename-buffer exwm-class-name)))

  (defun md/exwm-rename-buffer-by-title ()
    (when (or (not exwm-instance-name)
              (string-prefix-p "sun-awt-X11-" exwm-instance-name)
              (string= "gimp" exwm-instance-name))
      (exwm-workspace-rename-buffer exwm-title)))

  :hook ((exwm-update-class . md/exwm-rename-buffer-by-class)
         (exwm-update-title . md/exwm-rename-buffer-by-title))

  :custom
  (exwm-show-all-buffers t)
  (exwm-layout-show-all-buffers t)
  (exwm-workspace-number 1 "Only use a single exwm workspace")
  (exwm-input-global-keys
   `(;; Bind "s-r" to exit char-mode and fullscreen mode.
     ([?\s-r] . exwm-reset)

     ;; Make leader easily accessible
     (,(kbd "C-<SPC>") . md/leader-map)
     (,(kbd "s-<SPC>") . md/consult-launch)

     (,(kbd "s-$") . md/screenshot-image-selection)
     (,(kbd "s-%") . md/screenshot-video-selection-start)
     (,(kbd "s-^") . md/screenshot-video-stop)

     (,(kbd "s-<tab>") . eyebrowse-next-window-config)

     ([?\C-w] . splitscreen/prefix)
     ([?\s-w] . splitscreen/prefix)
     ([?\s-f] . exwm-layout-toggle-fullscreen))
   "exwm bindings that are always available")
  (exwm-input-simulation-keys
   `((,(kbd "C-w C-w") . [?\C-w]) ; The first C-w is the "splitscreen" prefix
     ([?\C-b] . [left])
     ([?\C-f] . [right])
     ([?\C-p] . [up])
     ([?\C-n] . [down])
     ([?\C-a] . [home])
     ([?\C-e] . [end]))
   "Rebindings that get sent through to X programs, eg. C-n/C-p can be down/up")

  :md/bind ((:map (exwm-mode-map)
                  ("C-q" . exwm-input-send-next-key)))
  :config
  ;; Suspending frame accidentally is very annoying with exwm
  (global-set-key (kbd "C-x C-z") nil)
  (exwm-enable))

;; randr / multi-monitor support for exwm
(use-package exwm-randr
  :disabled t
  :if (md/exwm-enabled)
  :after (exwm)
  :straight nil
  :config
  (exwm-randr-enable))

(use-package emacs
  ;; `:custom' is applied before `:init', and `initial-buffer-choice' needs this.
  :preface
  (defconst md/scratch-file-org "~/.emacs-scratch.org")

  ;; ======================================================================
  :init

  (defmacro md/with-widened-buffer (buffer-or-name &rest body)
    "Widen BUFFER-OR-NAME and execute BODY in the current buffer.
The restrictions on BUFFER-OR-NAME are restored afterwards.

This allows the calling code to not have to worry about manually
handling narrowed vs widened state."
    (let ((orig-buffer (gensym "orig-buffer")))
      `(let ((,orig-buffer (current-buffer)))
         (with-current-buffer ,buffer-or-name
           (save-restriction
             (save-excursion
               (widen)
               (with-current-buffer ,orig-buffer
                 ,@body)))))))

  (defun md/find-file-buffer (path)
    "Get or create a buffer visiting PATH without affecting current windows.

This is useful in situations where you have functions that accept a
buffer object but you only have the file path."
    (save-window-excursion
      (find-file path)
      (current-buffer)))

(defun md/messages-toggle ()
  "Visit or hide the *Messages* buffer"
  (interactive)
  (if (get-buffer-window "*Messages*")
      (delete-window (get-buffer-window "*Messages*"))
    (pop-to-buffer "*Messages*")))

  (defun md/save-if-not-remote ()
    "I usually save files often (eg. when exiting insert-mode in evil).
Usually this is helpful, but if I'm using tramp to edit a remote file,
it can result in extra latency."
    (interactive)
    (if (not (file-remote-p default-directory))
        (save-buffer)))

  (defun md/strip-whitespace-and-save ()
    "Helper to clean up whitespace and save, which I run often."
    (interactive)
    (delete-trailing-whitespace)
    (save-buffer))

  (defun md/file-info ()
    "Print info about the file in the minibuffer"
    (interactive)
    (message
     "%s | %s %d:%d | %s lines | [%s]"
     major-mode
     (buffer-file-name)
     (line-number-at-pos) ; current line
     (current-column) ; column
     (count-lines (point-min) (point-max)) ; total lines
     (let ((p (and (fboundp 'project-current) (project-current))))
       (if p
           (project-name p)
         "no project"))))

(defun md/project-copy-visited-file-path ()
  "Copy the file path relative to the current project root to the clipboard."
  (interactive)
  (if (buffer-file-name)
      (let* ((project-root (if (fboundp 'project-current)
                               (car (last (project-current)))
                             nil))
             (relative-path (if project-root
                                (file-relative-name buffer-file-name project-root)
                              buffer-file-name)))
        (kill-new relative-path)
        (message "Copied relative file path '%s'." relative-path))
    (message "No file is currently being visited.")))

  (defun md/toggle-debug-on-error ()
    "When enabled, this feature causes a debug buffer to pop up when there's an
    error. Helpful for er, debugging."
    (interactive)
    (setq debug-on-error (not debug-on-error))
    (message (format "debug-on-error %s" debug-on-error)))

  (defun md/status-message ()
    "Runs a script that prints some system info (time, battery etc.) and
echos results in the minibuffer. Only works on linux."
    (interactive)
    (let* ((message-log-max nil) ; ensure not logged in message buffer
           (output (s-trim-right
                    (shell-command-to-string "/f/users/matt/.config/i3-status-bash-once.sh")))
           (output-as-list (car (read-from-string output)))
           (propertized-string (mapconcat
                                (lambda (item)
                                  (concat
                                   (propertize (nth 0 item)
                                               'face
                                               `(:foreground ,(nth 2 item) :family "Font Awesome 5 Free" :height 0.6))
                                   (propertize (nth 1 item)
                                               'face
                                               `(:foreground ,(nth 2 item) :family "Noto sans" :height 0.7))))
                                output-as-list "")))
      (message propertized-string)))

  (defun md/fontify-buffer ()
    "Wrapper around font-lock-fontify-buffer, that tells me if it's working or not."
    (interactive)
    (if font-lock-mode
        (progn (call-interactively 'font-lock-fontify-buffer)
               (message "Fontified buffer"))
      (message "Not in font-lock-mode")))

  (defun md/font-size-incr ()
    "Increase the size of the default font."
    (interactive)
    (set-face-attribute 'default nil :height (+ (face-attribute 'default :height) 5)))

  (defun md/font-size-decr ()
    "Decrease the size of the default font."
    (interactive)
    (set-face-attribute 'default nil :height (- (face-attribute 'default :height) 6)))

  (defun md/remove-file-and-buffer ()
    "Kill the current buffer and delete the file it's visiting.
Calls `git rm` if appropriate."
    (interactive)
    (let ((filename (buffer-file-name)))
      (when
          (and filename
               (string= (read-string (format "Delete %s? (y/n) " filename)) "y"))
        (if (vc-backend filename)
            (vc-delete-file filename)
          (progn
            (delete-file filename)
            (message "Deleted file %s" filename)
            (kill-buffer))))))

  (defun md/rename-file-and-buffer ()
    "Rename the current buffer and the file it's visiting.
Calls `git mv` if appropriate."
    (interactive)
    (let ((filename (buffer-file-name)))
      (if (not (and filename (file-exists-p filename)))
          (message "Buffer is not visiting a file!")
        (let ((new-name (read-file-name "New name: " filename)))
          (cond
           ((vc-backend filename) (vc-rename-file filename new-name))
           (t
            (rename-file filename new-name t)
            (set-visited-file-name new-name t t)))))))

  (defun md/expand-newlines ()
    "Replace \n characters with an actual newline.
Useful for making traceback strings readable."
    (interactive)
    (funcall-interactively 'replace-string "\\n" "
 " nil (region-beginning) (region-end)))

  (defun md/make-keymap-noop (kmap)
    "Overwrite bindings on a given keymap to perform a noop function.  There
might be a better way to do this (eg. unset the binding) but I've had this code
for ages and it seems to work."
    (mapc (lambda (key)
            (bind-key key 'ignore kmap)
            (bind-key (concat "C-" key) 'ignore kmap)
            (bind-key (concat "M-" key) 'ignore kmap)
            (bind-key (concat "C-M-" key) 'ignore kmap)
            (bind-key (capitalize key) 'ignore kmap)
            (bind-key (concat "C-" (capitalize key)) 'ignore kmap)
            (bind-key (concat "M-" (capitalize key)) 'ignore kmap)
            (bind-key (concat "C-M-" (capitalize key)) 'ignore kmap))
          '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m" "n" "o" "p" "q" "r"
            "s" "t" "u" "v" "w" "x" "y" "z"
            "1" "2" "3" "4" "5" "6" "7" "8" "9" "0"))
    (mapc (lambda (key)
            (bind-key key 'ignore kmap))
          '("SPC" "TAB")))

  (defun md/insert-blank-line-before ()
    "Util that I map to <leader>o to insert a new line."
    (interactive)
    (save-excursion
      (end-of-line)
      (open-line 1)
      (md/save-if-not-remote)))

  (defun md/quit-and-kill-window ()
    "Wrapper around `quit-window' that always kills the buffer."
    (interactive)
    (quit-window t))

  (defun md/system-lock ()
    "Linux util to lock the screen."
    (interactive)
    (shell-command "xset dpms force off >/dev/null 2>&1 & disown" nil nil))

  (defun md/system-sleep ()
    "Linux util to sleep."
    (interactive)
    (shell-command "systemctl suspend -i >/dev/null 2>&1 & disown" nil nil))

  (defun md/system-restart ()
    "Linux util to restart."
    (interactive)
    (shell-command "systemctl reboot -i >/dev/null 2>&1 & disown" nil nil))

  (defun md/system-shutdown ()
    "Linux util to shutdown."
    (interactive)
    (shell-command "systemctl poweroff -i >/dev/null 2>&1 & disown" nil nil))

  (defun md/screenshot-image-selection ()
    "Linux util to create a screenshot with a selection."
    (interactive)
    (shell-command ",screenshot --image-selection"))

  (defun md/screenshot-video-selection-start ()
    "Linux util to create a video screenshot with a selection."
    (interactive)
    (shell-command ",screenshot --video-selection-start"))

  (defun md/screenshot-video-stop ()
    "Linux util to stop a started video screenshot."
    (interactive)
    (shell-command ",screenshot --video-stop"))

  (defconst md/scratch-file-elisp "~/.emacs-scratch.el")
  (defun md/scratch-open-file-elisp ()
    "Open a persistent emacs-lisp scratch file in my home directory."
    (interactive)
    (find-file md/scratch-file-elisp))

  (defun md/scratch-open-file-org ()
    "Open a persistent org scratch file in my home directory."
    (interactive)
    (find-file md/scratch-file-org))

  (defun md/toggle-window-dedicated ()
    "Toggle whether the selected window is dedicated.

    Dedicated windows are fixed to displaying the current buffer."
    (interactive)
    (set-window-dedicated-p (selected-window) (not (window-dedicated-p)))
    (if (window-dedicated-p)
        (message "Dedicated")
      (message "Removed dedicated mode")))

  (defun md/disable-all-themes ()
    "Disable all current themes."
    (interactive)
    (mapc #'disable-theme custom-enabled-themes))

  (defun md/load-theme ()
    "Wrapper to make load-theme more useful.

We disable all enabled themes before new theme selection, and then
make sure that we properly reload by fontifying the buffer etc.

Uses consult-theme if available."
    (interactive)
    (md/disable-all-themes)
    (setq org-todo-keyword-faces nil)
    (if (fboundp 'consult-theme)
        ;; consult-theme previews themes on the fly as you select them
        (call-interactively 'consult-theme)
      (call-interactively 'load-theme))
    ;; I don't like when themes show the fringe or git gutter with a different
    ;; background colour in the margin, so ensure this always matches the
    ;; default background
    (face-spec-set 'fringe
                   `((t :inherit 'default
                        :background ,(face-attribute 'default :background))))
    (face-spec-set 'git-gutter:unchanged
                   `((t :inherit 'default
                        :background ,(face-attribute 'default :background))))
    (face-spec-set 'git-gutter:separator
                   `((t :inherit 'default
                        :background ,(face-attribute 'default :background))))
    ;; Other theme customising

    ;;(md/powerline-reset)
    (md/fontify-buffer)
    (set-window-buffer nil (current-buffer)))

(defmacro md/with-display-buffer-alist (rule &rest body)
  "Temporarily override `display-buffer-alist` with RULE for the duration of BODY.
RULE is a list describing the buffer display rule. This rule takes precedence
over any existing rules with the same match pattern."
  `(let ((original-display-buffer-alist display-buffer-alist))
     ;; Add the new rule at the front, so it takes precedence
     (unwind-protect
         (progn
           (push ,rule display-buffer-alist)
           ,@body)
       ;; Restore the original display-buffer-alist afterwards
       (setq display-buffer-alist original-display-buffer-alist))))

(defun md/display-buffer-in-overlay-margin (buffer _alist)
  "Display BUFFER as an overlay instead of a window.
To be called in display buffer alist config."
  (md/do-display-buffer-in-overlay-margin buffer)
  ;; Return nil to signal that we didn't use a regular window for display.
  ;; Return 'display-buffer-no-window to prevent displaying the buffer in a window.
  'display-buffer-no-window)

(defun md/do-display-buffer-in-overlay-margin (buffer)
  "Show the contents of BUFFER as an overlay popup to the right margin"
  (unless (bufferp buffer)
    (error "Argument must be a buffer object"))
  (let* ((content (with-current-buffer buffer
                    ;; Ensure font-lock is applied to the buffer
                    (font-lock-ensure)
                    (buffer-substring (point-min) (point-max))))
         ;; Strip trailing newlines from content
         (stripped-content (replace-regexp-in-string "\n\\'" "" content))
         ;; Split content into lines
         (lines (split-string stripped-content "\n"))
         (overlay-list nil)
         (event nil)
         ;; Determine the number of lines in the overlay content
         (overlay-line-count (length lines))
         (max-width 0)) ;; Initialize max-width

    ;; Process each line in the popup content
    (save-excursion
      ;; Calculate the maximum width of the buffer lines where the overlay will be displayed
      (dotimes (_ overlay-line-count)
        (end-of-line)
        (setq max-width (max max-width (current-column)))
        (forward-line 1)) ;; Move to the next line
      ;; Move back to the starting point
      (goto-char (point)))

    ;; Process each line in the popup content, inserting it at max-width + 2
    (save-excursion
      (dotimes (i (min overlay-line-count (- (line-number-at-pos (point-max)) (line-number-at-pos))))
        (let ((line-content (nth i lines))
              (target-column (+ max-width 2))) ;; Set the column to max-width + 2
          ;; Move to the corresponding line in the buffer
          (end-of-line)
          (let ((current-column (current-column)))
            ;; Calculate how many spaces are needed to pad to the target column
            (let ((padding (make-string (- target-column current-column) ?\s)))
              ;; Create an overlay at the current point with the padded content
              (let ((overlay (make-overlay (point) (point))))
                (overlay-put overlay 'after-string (concat padding line-content))
                (push overlay overlay-list))))
          (forward-line 1)))) ;; Move to the next line

    ;; Use unwind-protect to ensure the overlays are cleaned up even if an error occurs
    (unwind-protect
        (setq event (read-event))  ;; Capture the event (key press or quit)
      ;; Always clean up the overlays
      (mapc #'delete-overlay overlay-list))

    ;; If the event was a keypress, apply it to the buffer
    (when (characterp event)
      (setq unread-command-events (list event)))))

(defun md/do-display-buffer-in-overlay-insert (buffer)
  "Show the contents of BUFFER as an overlay popup inserted below the current line."
  (unless (bufferp buffer)
    (error "Argument must be a buffer object"))
  (let* ((content (with-current-buffer buffer
                    ;; Ensure font-lock is applied to the buffer
                    (font-lock-ensure)
                    (buffer-substring (point-min) (point-max))))
         ;; Strip trailing newlines from content
         (stripped-content (replace-regexp-in-string "\n\\'" "" content))
         (border (propertize (make-string 80 ?-) 'face 'font-lock-comment-face)) ;; Create a bordered string with face
         (bordered-content (concat border "\n"  ;; Top border with comment face
                                   stripped-content "\n" ;; Stripped content
                                   border "\n")) ;; Bottom border with comment face
         (overlay nil)
         (event nil))

    ;; Move the point to the beginning of the next line without inserting a newline
    (save-excursion
      (forward-line 1) ;; Move to the next line
      (move-beginning-of-line 1) ;; Move to the beginning of that line
      ;; Create an overlay that starts at this point and has no width
      (setq overlay (make-overlay (point) (point))))

    ;; Set the overlay to display the bordered popup text with preserved text properties
    (overlay-put overlay 'before-string bordered-content)

    ;; Use unwind-protect to ensure the overlay is cleaned up even if an error occurs
    (unwind-protect
        (setq event (read-event))  ;; Capture the event (key press or quit)
      (delete-overlay overlay)) ;; Always clean up the overlay

    ;; If the event was a keypress, apply it to the buffer
    (when (characterp event)
      (setq unread-command-events (list event)))))

  ;; ======================================================================
  :config
  ;; Start up in fullscreen mode
  (toggle-frame-fullscreen)

  ;; By default "?" in help-map shows some help thing, but I prefer the
  ;; global behaviour of showing the key bindings for the map
  (unbind-key "?" help-map)

  ;; If the custom system is going to write to a file, don't do it in init.el -
  ;; use this file instead.
  (setq custom-file (md/emacs-get-path "custom.el"))

  ;; Wrap to 80 characters by default
  (setq-default fill-column 80)

  ;; The toolbar appears in the GUI frame. I don't want it:
  (if (fboundp 'tool-bar-mode) (tool-bar-mode -1))

  ;; The menu bar is intrusive in terminal Emacs, so disable it. On the macos
  ;; app it appears as any other app toolbar at the top of the screen, which is
  ;; fine.
  (when (or (not (display-graphic-p))
            (string= (system-name) "arch"))
    (menu-bar-mode -1))

  ;; The cursor blinks by default. Disable it.
  (blink-cursor-mode -1)

  ;; Don't show scrollbars.
  (scroll-bar-mode -1)

  ;; Enable recentf so I can visit recent files..
  (recentf-mode 1)

  ;; There are various minor modes that I don't use that I've seen enabled in
  ;; the past. Make sure they're disabled.
  (dolist (this-minor-mode
           '(csv-field-index-mode
             file-name-shadow-mode
             global-magit-file-mode
             mouse-wheel-mode))
    (when (fboundp this-minor-mode)
      (funcall this-minor-mode 0)))

  ;; ======================================================================
  :custom
  (inhibit-splash-screen t "I don't want to see the splash screen every time")
  (ring-bell-function 'ignore "Don't make a ridiculous noise when pressing C-g etc.")

  (scroll-margin 1 "How close the cursor should be to edge of page before scrolling")
  (scroll-conservatively 999 "")
  (scroll-step 1 "Only scroll one row at a time. Default behaviour is to centre the row")

  (left-margin-width (if (md/terminal-daemon-p) 0 4) "Whitespace to the left of the window")
  (indent-tabs-mode nil "Use spaces instead of tabs")
  (tab-width 4 "Use 4 spaces for tabs")
  (tab-always-indent nil "Don't do magic indenting when I press tab")
  (line-spacing 0.4 "Increase the default line spacing ")

  (message-log-max 5000 "Increase default size of message buffer")
  (backup-directory-alist `(("." . ,(md/emacs-get-path ".backups"))) "Put backup files in .backups instead of dropping them everywhere")
  (delete-by-moving-to-trash t "Use the system's trash feature.")
  (recentf-max-saved-items 200 "Increase the number of recentf files")

  (vc-follow-symlinks t "I don't want to confirm this every time")
  (epg-pinentry-mode 'loopback "When showing the GPG prompt, use the minibuffer instead of popping up a separate GUI dialog box")

  (initial-buffer-choice md/scratch-file-org "Open my org scratch file on startup")

  (project-switch-commands '((project-find-file "Find file" "f")
                             (md/consult-find-dwim "Find dwim" "F")
                             (project-kill-buffers "Kill buffers" "k")
                             (consult-project-buffer "Buffers" "p")
                             (md/consult-ripgrep-dwim "Grep dwim" "/")))

  (display-buffer-alist
   `(("\\*shell"
      (display-buffer-reuse-window display-buffer-same-window))
     ("\\*edit-indirect"
      (display-buffer-same-window))
     ("*\\(help\\|Help\\|Messages\\|Warnings\\|Compile-\\|chatgpt\\|eldoc\\|eglot-help\\|gptel-log\\)"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . (lambda (win)
                         ;; Adjust window height to fit buffer contents, up to a max height of 10 lines
                         (fit-window-to-buffer win 25 4))))
     ("\\*ghostel\\*"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.33))
     ("\\magit: "
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . left)
      (window-width . 80))
     ("\\COMMIT_EDITMSG"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . left)
      (window-width . 68))
     ("\\magit-log: "
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.33))
     ("\\*Gofmt Errors\\*"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.10))
     ("\\*babel-" ;; Name prefix I'll use for babel sessions as they don't have a naming convention
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.33))
     ("*\\(Agenda Commands\\|Org Select\\)\\*" ;; Annoying org popups - agenda and capture selection
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.33))
     ("CAPTURE-.+"  ;; Org capture buffer
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (window-height . 0.33)))
   "Customise how buffers are displayed. I used to use Shackle but I'm trying to stick to this for simplicity")

  (switch-to-buffer-obey-display-actions t "Ensure display-buffer-alist gets used when running switch-to-buffer, which would otherwise bypass it")

  (safe-local-variable-values
   '((org-confirm-babel-evaluate . nil)
     (org-time-stamp-formats . ("%Y-%m-%d" . "%Y-%m-%d %H:%M")))
   "Stop prompting me to accept these local variables")

  ;; ======================================================================
  :md/bind ((:map (global-map)
                  ("C-<SPC>" . md/leader-map))
            (:map (md/leader-map)
                  ("+" . md/font-size-incr)
                  ("-" . md/font-size-decr)
                  ("tx" . font-lock-mode)
                  ("x" . execute-extended-command) ; M-x
                  ("f" . find-file)
                  ("U" . undo-tree-visualize)
                  ("o" . md/insert-blank-line-before)

                  ("'o" . md/scratch-open-file-org)
                  ("'e" . md/scratch-open-file-elisp)

                  ("jf" . project-find-file)
                  ("jj" . project-switch-project)
                  ("jk" . project-kill-buffers)

                  ;; buffers
                  ("w" . save-buffer)
                  ("W" . md/strip-whitespace-and-save)
                  ("k" . kill-buffer)
                  ("bi" . md/file-info)
                  ("bk" . kill-buffer)
                  ("br" . read-only-mode)

                  ;; eval
                  ("ef" . eval-defun)
                  ("ee" . eval-last-sexp)
                  ("eb" . eval-buffer)
                  ("eE" . eval-expression)   ; in minibuffer
                  ("ex" . md/fontify-buffer)
                  (";m" . md/messages-toggle)

                  ;; Emacs
                  ("Ek" . kill-emacs)
                  ("Es" . server-start)
                  ("Ep" . list-processes)
                  ("Ed" . md/toggle-debug-on-error)

                  ;; Packages
                  ("Pi" . straight-use-package)

                  ;; Formatting
                  ("Fj" . json-pretty-print)
                  ("Fs" . sort-lines)
                  ("Fn" . md/expand-newlines)

                  ;; Toggle misc
                  ("tw" . toggle-truncate-lines)
                  ("tt" . md/load-theme)
                  ("tD" . md/toggle-window-dedicated)
                  ("t <tab>" . whitespace-mode)

                  ;; Help
                  ("h" . help-map))

            (:map (help-map)
                  ;; These seem natural as I use f/v a lot for viewing help
                  ;; on functions/variables
                  ("F" . find-function) ;; Overwrites info-goto but I never use that
                  ("V" . find-variable)
                  ("x" . describe-face)
                  ("X" . describe-text-properties)
                  ("K" . describe-personal-keybindings))))

(use-package emacs
  :if (eq system-type 'darwin)

  :config
  ;; If this isn't set then pasting via Alfred doesn't work
  (if (eq window-system 'ns)
      (global-set-key (kbd "M-v") 'evil-paste-after))

  :custom
  ;; Set alt/option to use its default behaviour in OS X , so I can do
  ;; eg. alt+3 to insert #. By default in Emacs this is Meta, but I find Meta more
  ;; accessible on the left cmd key.
  (ns-option-modifier nil)

  ;; This is the default, and seems to handle the standard cmd key
  ;; bindings, so apple cmd+c runs super+c in emacs, etc. I don't use them
  ;; much, but they might be useful sometimes.
  (ns-right-command-modifier 'super)

  ;; Instead of the cmd bindings (that I don't use much), use the left
  ;; cmd key for Meta bindings. This is easier to reach than the default Meta
  ;; key (which is alt).
  (ns-command-modifier 'meta))

(use-package undo-tree
  :demand t
  :custom
  (undo-tree-auto-save-history nil "Don't save undo tree history files everywhere")
  :config (global-undo-tree-mode 1))

(use-package key-chord
  :straight nil
  :load-path "vendor/key-chord"
  :custom
  (key-chord-two-keys-delay 0.4 "Set key delay")
  :config
  (key-chord-mode 1))

(use-package evil
  :demand t
  :after (undo-tree)

  :config
  (defun md/goto-definition-dwim ()
    (interactive)
    (evil-set-jump)
    (if (and
         (fboundp 'md/org-goto-ticket-at-point) ;; Will only be set when org loaded
         (string-match "^.*ORG-[0-9]+.*$" (thing-at-point 'symbol t)))
        (call-interactively 'md/org-goto-ticket-at-point)
      (call-interactively 'evil-goto-definition)))

  (defun md/normal-state-and-save ()
    "I bind this to jj and use it to exit insert-state and save."
    (interactive)
    (evil-normal-state)
    (md/save-if-not-remote))

  ;; Easy ways to leave insert and replace state
  (key-chord-define evil-insert-state-map "jj" 'md/normal-state-and-save)
  (key-chord-define evil-insert-state-map "jk" 'evil-normal-state)
  (key-chord-define evil-replace-state-map "jj" 'md/normal-state-and-save)
  (key-chord-define evil-replace-state-map "jk" 'evil-normal-state)

  (defun md/evil-fill (&optional start end)
    "A DWIM fill function for the highlighted region or current paragraph."
    (interactive
     (if (use-region-p)
         (list (region-beginning) (region-end))
       (list nil nil)))
    (if (string= evil-state "visual")
        (fill-region start end)
      (fill-paragraph)))

  (defun md/evil-unfill (&optional start end)
    "Opposite of md/evil-fill."
    (interactive
     (if (use-region-p)
         (list (region-beginning) (region-end))
       (list nil nil)))
    (if (string= evil-state "visual")
        (let ((fill-column most-positive-fixnum))
          (fill-region start end))
      (let ((fill-column most-positive-fixnum))
        (fill-paragraph))))

  (defun md/move-line-up ()
    "Move the current line up one row."
    (interactive)
    (let ((col (current-column))
          ;; For org-agenda I like that you can temporarily change order of items, so ignore readonly
          (inhibit-read-only (eq major-mode 'org-agenda-mode)))
      (transpose-lines 1)
      (forward-line -2)
      (evil-goto-column col)))

  (defun md/move-line-down ()
    "Move the current line down one row."
    (interactive)
    (let ((col (current-column))
          ;; For org-agenda I like that you can temporarily change order of items, so ignore readonly
          (inhibit-read-only (eq major-mode 'org-agenda-mode)))
      (forward-line 1)
      (transpose-lines 1)
      (forward-line -1)
      (evil-goto-column col)))

  :md/bind ( ;; Like my vimrc, remap  ; to : and , to ;
            (:map (evil-motion-state-map)
                  (";" . evil-ex)
                  ("," . evil-repeat-find-char))
            ;; Like in the terminal. Mainly useful in minibuffer
            (:map (evil-insert-state-map)
                  ;; Use this instead of the default evil-complete-next, as
                  ;; completion-at-point integrates with consult etc. by default.
                  ("C-n" . completion-at-point)
                  ;; Emacs movement
                  ("C-a" . move-beginning-of-line)
                  ("C-e" . move-end-of-line))
            (:map (evil-visual-state-map)
                  ("SPC" . md/leader-map)
                  ("H" . move-beginning-of-line)
                  ("L" . move-end-of-line))
            ;; Various common bindings I use
            (:map (evil-normal-state-map)
                  ("H" . move-beginning-of-line)
                  ("L" . move-end-of-line)
                  ("(" . evil-previous-open-paren)
                  (")" . evil-next-close-paren)
                  ("j" . evil-next-visual-line)  ; equivalent of mapping to gj/gk
                  ("k" . evil-previous-visual-line)
                  ("M-j" . md/move-line-down)
                  ("M-k" . md/move-line-up)
                  ("M-h" . evil-shift-left-line)
                  ("M-l" . evil-shift-right-line)
                  ("C-l" . evil-jump-forward) ;; See setting below - we use this instead of vim's default C-i
                  ("gd" . md/goto-definition-dwim)
                  ("gD" . xref-find-references)  ;; Like the opposite to gd, which goes to definition
                  ("SPC" . md/leader-map))
            (:map (md/leader-map)
                  ("q" . md/evil-fill)
                  ("Q" . md/evil-unfill)
                  ("cc" . comment-or-uncomment-region)
                  ("y" . md/project-copy-visited-file-path))
            ;; The *Warnings* buffer loads in normal mode, and I want to be able to quit
            ;; it easily
            (:map (special-mode-map . normal)
                  ("q" . quit-window))
            ;; Help bindings
            (:map (help-mode-map . normal)
                  ("q" . quit-window)
                  ("C-i" . help-go-forward)
                  ("C-o" . help-go-back)
                  ("<RET>" . help-follow-symbol)))
  :init
  ;; Don't jump forward using C-i - we want to insert a TAB instead. This also
  ;; fixes issue where enabling evil prevents TAB from cycling headings in org-mode.
  ;; Seems like this has to be set before loading evil.
  (setq evil-want-C-i-jump nil)

  :custom
  (evil-echo-state nil "Don't put insert/visual etc in minibuffer")
  (evil-goto-definition-functions
   '(evil-goto-definition-xref
     evil-goto-definition-imenu
     evil-goto-definition-semantic
     evil-goto-definition-search)
   "Prefer xref for jumping to definition, as this means we get the Eglot jump-to feature when enabled. By default this prefers imenu")

  :config
  ;; I keep accidentally quiting with :q. Just deleting the window is enough
  (evil-ex-define-cmd "q[uit]" 'evil-window-delete)

  ;; Evil's undo functionality should be undo-tree
  (evil-set-undo-system 'undo-tree)

  ;; Use vi keys to navigate help-mode
  (evil-set-initial-state 'help-mode 'normal)

  (evil-mode 1))

(use-package evil-surround
  :config
  (global-evil-surround-mode 1))

(use-package emacs
  :after (evil)
  :init
  (defvar splitscreen/mode-map (make-sparse-keymap))
  (define-prefix-command 'splitscreen/prefix)

  (defun splitscreen/window-left () (interactive) (evil-window-left 1))
  (defun splitscreen/window-right () (interactive) (evil-window-right 1))
  (defun splitscreen/window-up () (interactive) (evil-window-up 1))
  (defun splitscreen/window-down () (interactive) (evil-window-down 1))

  (defun splitscreen/increase-width () (interactive) (evil-window-increase-width 10))
  (defun splitscreen/decrease-width () (interactive) (evil-window-decrease-width 10))
  (defun splitscreen/increase-height () (interactive) (evil-window-increase-height 10))
  (defun splitscreen/decrease-height () (interactive) (evil-window-decrease-height 10))

  (defun md/close-side-windows ()
    "Close any visible side windows defined in display-buffer-alist."
    (interactive)
    (walk-windows (lambda (window)
                    (when (and (window-live-p window)
                              (let ((side (window-parameter window 'window-side)))
                                (or (eq side 'left)
                                    (eq side 'right)
                                    (eq side 'top)
                                    (eq side 'bottom))))
                      (delete-window window)))))

  ;; We override these. Just declare them as part of the splitscreen map, not
  ;; evil-window-map.
  (define-key evil-window-map (kbd "h") nil)
  (define-key evil-window-map (kbd "j") nil)
  (define-key evil-window-map (kbd "k") nil)
  (define-key evil-window-map (kbd "l") nil)
  (define-key evil-window-map (kbd "n") nil)
  (define-key evil-window-map (kbd "p") nil)
  (define-key evil-window-map (kbd "c") nil)
  (define-key evil-window-map (kbd "C-h") nil)
  (define-key evil-window-map (kbd "C-j") nil)
  (define-key evil-window-map (kbd "C-k") nil)
  (define-key evil-window-map (kbd "C-l") nil)
  (define-key evil-window-map (kbd "l") nil)
  (define-key evil-window-map (kbd "o") nil)
  (define-key evil-window-map (kbd "x") nil)

  (define-minor-mode splitscreen-mode
    "Provides tmux-like bindings for managing windows and buffers.
                 See https://github.com/mattduck/splitscreen"
    :init-value 1 ; enable by default
    :global 1
    :group 'convenience
    :keymap splitscreen/mode-map)

  :md/bind ((:map (splitscreen/mode-map)
                  ("C-w" . splitscreen/prefix))
            (:map (splitscreen/prefix)
                  ("h" . splitscreen/window-left)
                  ("j" . splitscreen/window-down)
                  ("k" . splitscreen/window-up)
                  ("l" . splitscreen/window-right)
                  ("C-h" . splitscreen/decrease-width)
                  ("C-j" . splitscreen/decrease-height)
                  ("C-k" . splitscreen/increase-height)
                  ("C-l" . splitscreen/increase-width)
                  ("s-h" . splitscreen/decrease-width)
                  ("s-j" . splitscreen/decrease-height)
                  ("s-k" . splitscreen/increase-height)
                  ("s-l" . splitscreen/increase-width)
                  ("%" . split-window-right)
                  ("\"" . split-window-below)
                  ("x" . delete-window)
                  ("q" . delete-window)
                  ("SPC" . balance-windows)
                  (";" . md/close-side-windows))))

(use-package winner
  ;; I hit some issue using this with exwm
  :if (not (md/exwm-enabled))
  :straight nil
  :config (winner-mode 1)
  :md/bind ((:map (splitscreen/prefix)
                  ("u" . winner-undo)
                  ("U" . winner-redo))))

(use-package org
  :init
  (defun md/org-timestamp-time-inactive-no-confirm ()
    "Insert inactive time timestamp without prompting the user"
    (interactive)
    (org-insert-time-stamp (current-time) t t))

  (defun md/org-timestamp-date-inactive-no-confirm ()
    "Insert inactive date timestamp without prompting the user"
    (interactive)
    (org-insert-time-stamp (current-time) nil t))

  (defun md/org-goto-last-timestamp ()
    "Move cursor to the most recent org timestamp in the current buffer"
    (interactive)
    (let ((most-recent-date nil)
          (timestamp-start nil))
      (org-element-map (org-element-parse-buffer) 'timestamp
        (lambda (timestamp)
          (let ((ts (org-element-property :raw-value timestamp)))
            (when (or (not most-recent-date)
                      (time-less-p (date-to-time most-recent-date) (date-to-time ts)))
              (setq most-recent-date ts)
              (setq timestamp-start (org-element-property :begin timestamp))))))
      (when timestamp-start
        (goto-char timestamp-start))))

  (defun md/org-narrow-next ()
    "Show a narrowed view of the next org node in the buffer.
Can be used to cycle through nodes one by one."
    (interactive)
    (when (buffer-narrowed-p)
      (widen))
    (call-interactively 'org-next-visible-heading)
    (org-narrow-to-subtree)
    (outline-hide-subtree)
    (org-fold-show-entry)
    (org-fold-show-children))

  (defun md/org-narrow-prev ()
    "Show a narrowed view of the previous org node in the buffer.
Can be used to cycle through nodes one by one."
    (interactive)
    (when (buffer-narrowed-p)
      (widen))
    (call-interactively 'org-previous-visible-heading)
    (org-narrow-to-subtree)
    (outline-hide-subtree)
    (org-fold-show-entry)
    (org-fold-show-children))

  (defconst md/org-review-property "LAST_REVIEWED"
    "Property recording when I last reviewed a particular headline.")

  (defun md/org-review ()
    "Set the LAST_REVIEWED property to the current date/time"
    (interactive)
    (org-set-property md/org-review-property ; currently this is LAST_REVIEWED
                      (with-temp-buffer
                        (org-insert-time-stamp (current-time) nil t)))) ; Inactive stamp

  (defun md/org-ticket ()
    "Insert a ticket number with the fixed prefix ORG in the format ORG-<num>.
Adds the ticket number to the selected heading and as a `TICKET` property.
If a `TICKET` property is already present, the function returns early."
    (interactive)
    (let ((prefix "ORG")
          (max-ticket-num 0)
          (new-ticket-num)
          (new-ticket))

      ;; Check if TICKET property already exists
      (if (org-entry-get nil "TICKET")
          (message "This item already has a TICKET property.")

        ;; Find the highest ticket number by looking at TICKET properties in the buffer
        (org-map-entries
         (lambda ()
           (let ((ticket (org-entry-get nil "TICKET")))
             (when (and ticket (string-match (concat "^" prefix "-\\([0-9]+\\)") ticket))
               (let ((num (string-to-number (match-string 1 ticket))))
                 (setq max-ticket-num (max max-ticket-num num))))))
         nil
         'agenda)

        ;; Increment the ticket number
        (setq new-ticket-num (1+ max-ticket-num))
        (setq new-ticket (format "%s-%d" prefix new-ticket-num))

        ;; Insert ticket at heading start if not already present
        (org-edit-headline
         (if (string-match (concat "^" prefix "-[0-9]+") (org-get-heading t t t t))
             (replace-match new-ticket nil nil (org-get-heading t t t t))
           (concat new-ticket " " (org-get-heading t t t t))))

        ;; Add TICKET property to the current entry
        (org-set-property "TICKET" new-ticket)

        ;; Feedback message
        (message "%s" new-ticket))))

  (defun md/org-goto-ticket-at-point ()
    "Go to the Org entry with a `TICKET` property matching the ticket ID at point.
The ticket ID at point should match the format ORG-<num> (e.g., ORG-1).
Searches across all Org agenda files."
    (interactive)
    (let* ((word
            ;; I was originally using thing-at-point, but I couldn't find a type
            ;; (like 'word or 'symbol) that consistently returned the current word
            ;; like vim would do with yiW -- in certain modes the dash character
            ;; would be used to terminate the thing. So instead we start by looking
            ;; at the whole line and figure it out from there. There must be a
            ;; simpler approach.
            (save-excursion
              (let ((line (thing-at-point 'line t)))
                (when (string-match "\\(ORG-[0-9]+\\)" line)
                  (let ((match-start (match-beginning 1))
                        (match-end (match-end 1)))
                    (let ((line-start (line-beginning-position)))
                      (setq match-start (+ line-start match-start))
                      (setq match-end (+ line-start match-end)))
                    (if (and (>= (point) match-start)
                             (< (point) match-end))
                        (message "%s" (match-string 1 line))
                      nil))))))
           (ticket-id (and word (string-match "^ORG-[0-9]+$" word) word))
           (found-buffer nil)
           (found-point nil))

      (if (not ticket-id)
          (message "No valid ticket ID at point")
        ;; Search for the ticket in all agenda files
        (org-map-entries
         (lambda ()
           (when (string= (org-entry-get nil "TICKET") ticket-id)
             (setq found-buffer (current-buffer))
             (setq found-point (point))
             (org-fold-show-entry) ;; Reveal entry in case it's folded
             (message "Found ticket ID %s" ticket-id)))
         (format "+TICKET=\"%s\"" ticket-id) ;; Match entries with TICKET property equal to ticket-id
         'agenda) ;; Search within all agenda files

        (if found-buffer
            (progn
              (switch-to-buffer found-buffer)
              (goto-char found-point))
          (message "Ticket ID %s not found" ticket-id)))))

  (defun md/org-list-tickets ()
    "Use Consult to list and search entries with the ORG- `TICKET` property."
    (interactive)
    (let (ticket-alist cands)
      ;; Collect (num . marker)
      (org-map-entries
       (lambda ()
         (let ((ticket (org-entry-get nil "TICKET")))
           (when (and ticket (string-match "^ORG-\\([0-9]+\\)$" ticket))
             (let ((num (match-string 1 ticket)))
               (push (cons num (point-marker)) ticket-alist)))))
       nil 'agenda)

      (if (null ticket-alist)
          (message "No tickets found (no TICKET properties matching ORG-<num>).")
        ;; Sort descending by numeric ticket id
        (setq ticket-alist
              (sort ticket-alist
                    (lambda (a b)
                      (> (string-to-number (car a))
                         (string-to-number (car b))))))

        ;; Build visible candidates in that order: show heading + styled tags
        (setq cands
              (mapcar
               (lambda (pair)
                 (let* ((num (car pair))
                        (marker (cdr pair)))
                   (with-current-buffer (marker-buffer marker)
                     (goto-char marker)
                     (let* ((heading (org-get-heading t t t t))
                            (tags (org-get-tags))
                            (tagstr (when tags
                                      (mapconcat
                                       (lambda (tg)
                                         (propertize (concat ":" tg ":")
                                                     'face 'org-tag))
                                       tags " ")))
                            (display (if tagstr
                                         (format "%s  %s" heading tagstr)
                                       heading)))
                       ;; Candidate *matches on number only*, displays heading+tags
                       (propertize num 'display display)))))
               ticket-alist))

        ;; Consult picker
        (let ((state (consult--jump-state)))
          (when-let* ((loc (consult--read
                            cands
                            :prompt "Ticket #: "
                            :require-match t
                            :sort nil
                            :category 'consult-location
                            :state state
                            :lookup (lambda (cand &rest _)
                                      (cdr (assoc (substring-no-properties cand)
                                                  ticket-alist))))))
            (funcall state loc :done)
            (org-fold-show-entry)
            (org-reveal))))))

  (defun md/org-list-timestamps ()
    "Basic listing of inactive org timestamps in the current buffer.

Generated code with some basic edits, seems to work ok.

Doesn't widen buffer or jump to other files, I'm assuming that makes perf worse.

Has some hardcoded limits only the number of timestamps we parse and show, but
hopefully those are high enough to never be an issue."
    (interactive)
    (let* ((match-limit 10000)
           (result-limit 50)
           ;; Org regexp for inactive timestamps
           (re org-ts-regexp-inactive)
           (matches '()))
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward re nil t)
          (let* ((pos (match-beginning 0))
                 (ts  (match-string-no-properties 0))
                 (time (ignore-errors (org-time-string-to-time ts)))
                 (line (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
                 (m (copy-marker pos)))
            ;; Push newest, then trim to last MATCH-LIMIT entries
            (push (list time m line pos) matches)
            (when (> (length matches) match-limit)
              (setcdr (nthcdr (1- match-limit) matches) nil)))))

      (if (null matches)
          (message "No inactive timestamps found in the current buffer (respecting narrowing).")
        ;; Sort reverse-chronological (nil times last)
        (setq matches
              (sort matches
                    (lambda (a b)
                      (let ((ta (car a)) (tb (car b)))
                        (cond
                         ((and ta tb) (time-less-p tb ta)) ; descending
                         (ta t)
                         (tb nil)
                         (t nil))))))

        ;; Take top RESULT-LIMIT after sorting
        (when (> (length matches) result-limit)
          (setcdr (nthcdr (1- result-limit) matches) nil))

        ;; Build Consult candidates
        (let ((table (make-hash-table :test 'equal))
              (cands '()))
          (dolist (it matches)
            (pcase-let ((`(,_time ,marker ,line ,pos) it))
              ;; Invisible suffix prevents collisions for identical lines
              (let* ((uniq (propertize (format " \u2063%d" pos) 'invisible t))
                     (cand (concat line uniq)))
                (puthash (substring-no-properties cand) marker table)
                (push cand cands))))
          (setq cands (nreverse cands))

          (let ((state (consult--jump-state)))
            (when-let* ((loc (consult--read
                              cands
                              :prompt "Timestamp: "
                              :require-match t
                              :sort nil
                              :category 'consult-location
                              :state state
                              :lookup (lambda (cand &rest _)
                                        (gethash (substring-no-properties cand) table)))))
              (funcall state loc :done)
              (when (derived-mode-p 'org-mode)
                (ignore-errors (org-reveal)))
              (recenter)))))))

  :config

  (defun md/org-link-sync ()
    "Sync an org-link to show the target headline as the contents.

When the cursor is on an org-link that uses the ID type, lookup the
current state of the linked headline, and replace the link contents
with the current headline value.

For example, an \"outdated\" link like this:

    [[id:3C5473CB][My link contents description]]

Might be replaced by an up-to-date link like this:

    [[id:3C5473CB][DONE [#A] The current headline]]"
    (interactive)
    (let* ((link-context (org-element-context))
           (type (org-element-property :type link-context))
           (path (org-element-property :path link-context))
           (point-begin (org-element-property :contents-begin link-context))
           (point-end (org-element-property :contents-end link-context)))
      (when (and path (equal type "id"))
        (let ((new-link-text
               (md/with-widened-buffer (md/find-file-buffer (org-id-find-id-file path))
                                       (save-window-excursion
                                         (org-open-at-point)
                                         (org-get-heading t nil nil nil)))))
          (goto-char point-begin)
          (delete-region point-begin point-end)
          (insert (format "%s" new-link-text)))
        (goto-char point-begin))))

  (defun md/org-ctrl-c-ctrl-c ()
    "I use this to add custom handlers and behaviour to C-c C-c.

For example, C-c- C-c is often used to update the state of org elements, and so
it feels like a natural way for me to call md/org-link-sync, because that
function updates the state of a ID link to be in sync with the target heading."
    (condition-case nil
        (let* ((link-context (org-element-context))
               (type (org-element-property :type link-context)))
          (cond
           ((and (eq (car link-context) 'link) (equal type "id"))
            (md/org-link-sync)
            t)  ; Returning t tells org-ctrl-c-ctrl-c that we did something
           (t nil)))  ; Tell org-ctrl-c-ctrl-c there was no match
      (error nil)))  ; Catch any errors in case org-element-context failed
  (add-hook 'org-ctrl-c-ctrl-c-hook 'md/org-ctrl-c-ctrl-c)

  (defun md/org-toggle-link-display ()
    "Call `org-toggle-link-display' and ensure links are redrawn.

By default, `org-toggle-link-display' does not force any kind of redraw
of the links in the buffer. AFAICT this /does/ happen by accident if
you call it via \\[execute-extended-command] - I don't know if that's
universal but it does happen for me, I assume because of the focus
switch away from the original buffer to the vertico/helm buffer and
then back."
    (interactive)
    (org-toggle-link-display)
    (org-restart-font-lock))

  ;; Turn `org-list-struct-fix-box' into a no-op.
  ;;
  ;; [2023-08-23]: By default, if an org list item is checked using the square-bracket
  ;; syntax [X], then org will look for a parent checkbox, and if all child items are
  ;; checked, it will set [X] on the parent too. This isn't how I personally use
  ;; child items -- I'll often use child checkboxes as subtasks, but it's almost
  ;; never an exhaustive list of everything that has to be done to close out the
  ;; parent -- and so I'd prefer to just control the parent checkbox state manually, or ideally to opt-in to this
  ;; behaviour by using a syntax similar to [/], which is used to show the count
  ;; of completed children.
  ;;
  ;; AFAICT org-mode doesn't provide a way to customise this behaviour, /but/ the
  ;; behaviour all seems to be implemented in 'org-list-struct-fix-box'. And so I'm
  ;; trying something out by turning it into a no-op. It seems to work nicely initially,
  ;; but I won't be surprised if it causes an issue at some point because it's very
  ;; hacky.
  (advice-add 'org-list-struct-fix-box :override #'ignore)

  ;; Another small org list / checkbox change here: add basic support for customising the
  ;; face for done '[X]' checkbox items.
  (defface md/org-checkbox-done-face
    '((t :height 0.9 :strike-through t))
    "Face for the done checkboxes.

AFAICT Org doesn't provide a way to customise the face used for done [X] checkboxes.
I use this face with a very basic regex to match done checkbox items, and apply the
face to the checkbox itself, so I can visually distinguish between done vs open items
more easily.

I think some properties will get overridden by org's actual font lock keywords, and
I haven't looked into that, but basic things like assigning strikethrough works ok,
and that's all I need."
    :group 'md/faces)

  (font-lock-add-keywords 'org-mode '(("- \\(\\[X\\]\\)" 1 'md/org-checkbox-done-face)))

  ;; Ensure these are loaded
  (require 'ob-python)
  (require 'ob-shell)

  :md/bind ((:map (org-mode-map)
                  ("C-c d" . md/org-timestamp-date-inactive-no-confirm)
                  ("C-c t" . md/org-timestamp-time-inactive-no-confirm  )
                  ("C-c l" . md/org-insert-link-from-paste)
                  ("C-c L" . org-insert-last-stored-link)
                  ("C-c y" . org-store-link)
                  ("C-c C-y" . org-store-link)
                  ("C-c P" . org-priority-up)
                  ("C-c T" . org-todo)
                  ("C-c E" . org-set-effort)
                  ("C-c C-r" . md/org-review)
                  ("C-c C-i" . md/org-ticket)  ;; Overrides C-c C-tab on terminal but I don't use that
                  ("C-j" . md/org-narrow-next)
                  ("C-k" . md/org-narrow-prev))
            (:map (org-mode-map . normal)
                  ("C-j" . md/org-narrow-next)
                  ("C-k" . md/org-narrow-prev))
            (:map (global-map)
                  ("C-c c" . org-capture))
            (:map (md/leader-map)
                  ("a c" . org-capture)
                  ("a r" . org-refile)
                  ("RET" . org-capture)
                  ("a j" . org-clock-goto)
                  ("a i" . org-clock-in)
                  ("a o" . org-clock-out)
                  ("t l" . md/org-toggle-link-display)))

  :hook (
         ;; TODO - is this required or does it work by default?
         (org-mode . turn-on-auto-fill))

  :custom
  (org-modules nil "Optional add-ons, mostly link types I don't use. ol-gnus alone pulls in most of Gnus")
  (org-src-window-setup 'current-window "When editing a src block, just use the current window instead of rearranging the frame")
  (org-indirect-buffer-display 'current-window "Similar to org-src-window-setup - I find this more intuitive")
  (org-src-content-indentation 0 "Don't indent code in a src block. This way it's easier to edit inline in the org buffer")
  (org-startup-folded t "Don't expand org buffers on open")
  (org-log-done 'time "Add timestamp when set task as closed")
  (org-id-link-to-org-use-id 'create-if-interactive "Use :ID: values when calling org-store-link, instead of it storing a text-search link that can break easily")
  (org-level-color-stars-only nil "Colour the whole heading")
  (org-fontify-done-headline t "Colour done headings tomake them less prominent")
  (org-fold-catch-invisible-edits 'show-and-error "Try to prevent accidentally editing hidden lines")
  (org-adapt-indentation nil " Don't indent things for nested headings (eg. properties)")
  (org-clock-out-remove-zero-time-clocks t "Don't keep zero clocks")
  (org-ellipsis " …" "Use utf-8 ellipsis character when an item has hidden content")
  (org-hide-emphasis-markers nil "Whether to show the markup characters for bold/underline/emphasis etc")
  (org-pretty-entities nil "I don't really use special characters and don't want them showing up accidentally")
  (org-fontify-quote-and-verse-blocks t)
  (org-image-actual-width 400 "Set width for images as their original size can be too big sometimes")
  (org-bookmark-names-plist '(:last-refile "org-refile-last-stored"
                              :last-capture-marker "org-capture-last-stored-marker")
                            "Don't create a bookmark to the last captured item")
  (org-M-RET-may-split-line nil "If I press M-RET I want a new line, not to split the line")
  (org-goto-interface 'outline-path-completion "For org-goto, use completion rather than the weird default interface where you search through the file")
  (org-outline-path-complete-in-steps nil "Search the whole path rather than having to select the top-level heading first then the children")
  (org-refile-use-outline-path t "When refiling, show the full path to the node rather than just the node name")
  (org-priority-highest 65 "Priority A")
  (org-priority-lowest 68 "Priority D")
  (org-priority-default 68 "Default to D")
  (org-log-into-drawer t "Put state transitions into the LOGBOOK drawer, instead of the main body of the item")
  (org-latex-default-packages-alist
   '(("AUTO" "inputenc" t
      ("pdflatex"))
     ("T1" "fontenc" t
      ("pdflatex"))
     ("" "graphicx" t)
     ("" "grffile" t)
     ("" "longtable" nil)
     ("" "wrapfig" nil)
     ("" "rotating" nil)
     ("normalem" "ulem" t)
     ("" "amsmath" t)
     ("" "textcomp" t)
     ("" "amssymb" t)
     ("" "capt-of" nil)
     ("linktoc=all,colorlinks=true,linkcolor=black,urlcolor=blue" "hyperref" nil))
   "Very similar to the original value - I think I've just added the href customisation "))

(defvar-local md/org-save-in-progress nil
  "Non-nil while `md/org-save-buffers-after-command' is saving this buffer.")

(defun md/org-save-buffers-after-command (clean existing)
  "Save modified org file buffers that are in CLEAN or not in EXISTING."
  (dolist (buf (buffer-list))
    (when (or (memq buf clean) (not (memq buf existing)))
      (with-current-buffer buf
        ;; Wrapped commands call each other (eg. agenda todo calls `org-todo'),
        ;; which queues two saves. Writing a .gpg file waits on gpg and lets the
        ;; second timer run while the buffer still looks modified.
        (when (and (derived-mode-p 'org-mode) buffer-file-name (buffer-modified-p)
                   (not md/org-save-in-progress))
          (setq md/org-save-in-progress t)
          (unwind-protect (save-buffer)
            (setq md/org-save-in-progress nil)))))))

(defun md/advice-org-save-after (fn &rest args)
  "Call FN with ARGS, then save the org buffers that it modified.
The save runs from a timer, because `org-todo' only writes its state change log
line after the command has returned."
  (let* ((existing (buffer-list))
         (clean (seq-remove #'buffer-modified-p existing)))
    (prog1 (apply fn args)
      (run-at-time 0 nil #'md/org-save-buffers-after-command clean existing))))

(dolist (command '(org-agenda-deadline
                   org-agenda-priority
                   org-agenda-refile
                   org-agenda-schedule
                   org-agenda-set-effort
                   org-agenda-set-tags
                   org-agenda-todo
                   org-archive-subtree
                   org-capture-refile
                   org-clock-in
                   org-clock-out
                   org-refile
                   org-store-link
                   org-todo))
  (advice-add command :around #'md/advice-org-save-after))

(define-minor-mode md/evil-org-mode
  "Buffer local minor mode for evil-org"
  :init-value nil
  :lighter " EvilOrg"
  :keymap (make-sparse-keymap) ; defines md/evil-org-mode-map
  :group 'md/evil-org)

(use-package org
  :after (evil)

  :init
  (defun md/org-hook ()
    "Some behaviour overrides for org-mode"

    ;; Change tab widths to fit headline indents
    ;;
    ;; [2024-03-29] NOTE: since a recent org release lots of commands error if
    ;; tab width isn't set to 8. I previously had it as 2. Unsure implications of this.
    (setq tab-width 8
          evil-shift-width 2))

  (defun md/org-insert-link-from-paste ()
    "Perform org-insert-link with the current contents of the clipboard.

If a region is highlighted, then turn that region into a link using the
clipboard contents. Otherwise, prompt for a description"
    (interactive)
    ;; Region version - turn selected region into link
    (if (use-region-p)
        (let ((region-text (buffer-substring (region-beginning) (region-end))))
          (delete-region (region-beginning) (region-end))
          (org-insert-link
           nil
           (with-temp-buffer
             (evil-paste-after nil)
             (delete-trailing-whitespace)
             (buffer-string))
           region-text))

      ;; New link - prompt for description
      (org-insert-link
       nil
       (with-temp-buffer
         (evil-paste-after nil)
         (delete-trailing-whitespace)
         (buffer-string))
       (read-string "Description: "))))

  :md/bind ((:map (evil-insert-state-map)
                  ("C-c d" . md/org-timestamp-date-inactive-no-confirm)
                  ("C-c t" . md/org-timestamp-time-inactive-no-confirm))
            (:map (md/evil-org-mode-map . normal)
                  ("gk" . outline-previous-visible-heading)
                  ("gj" . outline-next-visible-heading)
                  ("gK" . md/org-narrow-prev)
                  ("gJ" . md/org-narrow-next)
                  ("gl" . md/org-goto-last-timestamp)
                  ("gL" . md/org-list-timestamps)
                  ("H" . org-beginning-of-line)
                  ("L" . org-end-of-line)
                  ("$" . org-end-of-line)
                  ("^" . org-beginning-of-line)
                  ("-" . org-cycle-list-bullet)
                  ("RET" . org-cycle)
                  ("TAB" . org-cycle))
            (:map (md/evil-org-mode-map . (normal insert))
                  ("M-l" . org-metaright)
                  ("M-h" . org-metaleft)
                  ("M-k" . org-metaup)
                  ("M-j" . org-metadown)
                  ("M-L" . org-shiftmetaright)
                  ("M-H" . org-shiftmetaleft)
                  ("M-K" . org-shiftmetaup)
                  ("M-J" . org-shiftmetadown)
                  ("C-c u" . org-priority-up)))

  :hook ((org-mode . md/org-hook)
         (org-mode . md/evil-org-mode)))

(define-minor-mode md/evil-org-agenda-mode
  "Buffer local minor mode for evil-org-agenda"
  :init-value nil
  :lighter " EvilOrgAgenda"
  :keymap (make-sparse-keymap) ; defines md/evil-org-agenda-mode-map
  :group 'md/evil-org-agenda)

(use-package org
  :after (evil)

  :init
  (defun md/org-agenda-todo ()
    "Wrap org-agenda-todo but always use the prefix. Saves me pressing C-u."
    (interactive)
    (setq current-prefix-arg '(4))  ; C-u
    (call-interactively 'org-agenda-todo))

  (defun md/org-agenda-toggle-flag-tag ()
    "Toggle a tag named \"flag\" for the current agenda entry.

Implementation largely copied from org-agenda-toggle-archive-tag."
    (interactive)
    (org-agenda-check-no-diary)
    (org-agenda-maybe-loop
     #'md/org-agenda-toggle-flag-tag nil nil nil
     (let* ((hdmarker (or (org-get-at-bol 'org-hd-marker)
                          (org-agenda-error)))
            (buffer (marker-buffer hdmarker))
            (pos (marker-position hdmarker))
            (inhibit-read-only t)
            newhead)
       (org-with-remote-undo buffer
         (with-current-buffer buffer
           (widen)
           (goto-char pos)
           (org-fold-show-context 'agenda)
           (let ((tags (org-get-tags)))
             (if (member "flag" tags)
                 (org-set-tags (delete "flag" tags))
               (org-set-tags (append tags '("flag")))))
           (end-of-line 1)
           (setq newhead (org-get-heading)))
         (org-agenda-change-all-lines newhead hdmarker)
         (beginning-of-line 1)))))

  (defun md/org-agenda-refile-no-update ()
    "Like `org-agenda-refile', but without refreshing the agenda buffer.
Refreshing adds latency, and I generally don't want it."
    (interactive)
    (org-agenda-refile nil nil t))

  ;; Not strictly an org util - if I need it anywhere else I'll move it out.
  (defun md/advice-suppress-delete-other-windows (fn &rest args)
    "Hacky advice to fix something I don't like about org-agenda and org-capture.

When calling org-agenda, before the '*Agenda Commands*' buffer is switched to,
there's a manual call to (delete-other-windows). These windows are restored once
you've selected an agenda command, but I find it jarring to have my windows
temporarily disappear, and as the '*Agenda Commands*' buffer is quite small, it
isn't necessary to delete everything else on my screen. Org-capture has a
similar issue.

Unfortunately there's no clean way to prevent this behaviour. Eg. for org-agenda
it happens inside (org-agenda-get-restriction-and-command) with an inlined call
to (delete-other-windows). This is a quite a long function, and isn't something
that I want to inline and redefine myself. So instead we have this hacky
dual-advice approach: this advice will create temporary advice to turn
delete-other-windows into a no-op, and then restore once the org
function has exited."
    (advice-add 'delete-other-windows :override
                'ignore
                '((name . "ignore")))
    (let ((result (condition-case nil
                      (apply fn args)
                    (t nil))))
      (advice-remove 'delete-other-windows "ignore")
      result))
  (advice-add 'org-agenda-get-restriction-and-command :around 'md/advice-suppress-delete-other-windows '((name . "ignore")))
  (advice-add 'org-capture :around 'md/advice-suppress-delete-other-windows '((name . "ignore")))

  :config
  ;; When org-agenda loads I want to be able to use j/k etc for navigation like any buffer.
  (evil-set-initial-state 'org-agenda-mode 'normal)

  :md/bind ((:map (global-map)
                  ("C-c a" . org-agenda))
            (:map (md/leader-map)
                  ("a a" . org-agenda)
                  ("TAB" . org-agenda))
            (:map (md/evil-org-agenda-mode-map . normal)
                  ;; Next/previous line
                  ("j" . org-agenda-next-line)
                  ("n" . org-agenda-next-line)
                  ("C-n" . org-agenda-next-line)
                  ("k" . org-agenda-previous-line)
                  ("p" . org-agenda-previous-line)
                  ("C-p" . org-agenda-previous-line)

                  ("TAB" . org-agenda-goto)  ; Goto selected item in other window
                  ("RET" . org-agenda-switch-to)  ; Replace agenda with this item
                  ("t" . md/org-agenda-todo)  ; Cycle todo state
                  ("P" . org-agenda-priority-up)
                  ("E" . org-agenda-set-effort)
                  ("R" . md/org-agenda-refile-no-update)
                  ("T" . org-agenda-set-tags)
                  ("C" . org-agenda-columns)
                  ("f" . md/org-agenda-toggle-flag-tag)  ; toggle "flag" tag on current item

                  ;; Copy ID link to the heading
                  ("Y" . org-store-link)
                  ("C-c y" . org-store-link)
                  ("C-c C-y" . org-store-link)

                  ("]" . org-agenda-later)
                  ("[" . org-agenda-earlier)

                  ("q" . org-agenda-quit)
                  ("r" . org-agenda-redo)  ; Recalculate the agenda
                  ("v" . org-agenda-view-mode-dispatch)  ; Alter the view - toggle archived, logs, clocks etc.
                  ("\\" . org-agenda-filter-remove-all)  ; Remove existing filters
                  ("/" . org-agenda-filter-by-regexp)  ; Search
                  ("@" . org-agenda-filter)  ; Tag filter
                  ("'" . org-agenda-filter-by-category)  ; Show other items with same category as current
                  ("e" . org-agenda-filter-by-effort)
                  ("A" . org-agenda-append-agenda)))  ; Add another agenda

  :custom
  (org-agenda-restore-windows-after-quit nil "Whether to let org-agenda permanently mess with window layout")
  (org-agenda-window-setup 'current-window "The default of 'reorganize-frame reorganising all my windows in an annoying way. Using current-window makes it predictable")
  (org-agenda-sticky t "Cache org agenda until manually refreshed, to decrease wait times")
  (org-agenda-inhibit-startup t "Skip startup folding etc. in files that the agenda opens, to load faster")

  :hook ((org-agenda-mode . md/evil-org-agenda-mode)))

(use-package md-org-scan-tags
  :straight nil
  :load-path "vendor/md-org-scan-tags"
  :after org)

(use-package ox
  :defer t
  :straight nil
  :custom
  (org-export-use-babel nil "Don't evaluate code as part of export. Actually part of ob-exp, I might want to split this out")
  (org-export-headline-levels 6 "The last level that's still exported as a headline")
  (org-export-with-section-numbers 2 "How many levels to export with numbers")
  (org-export-with-sub-superscripts nil "Don't mess up things_with_underscores in html export"))

(use-package ox-html
  :defer t
  :straight nil
  :custom
  (org-html-validation-link nil "Don't link to the validation service in the HTML export")
  (org-html-postamble "<hr>")
  (org-html-head-include-default-style nil "Don't use org's default html export style")
  (org-html-head "
  <link rel=\"stylesheet\" href=\"https://cdnjs.cloudflare.com/ajax/libs/normalize/8.0.1/normalize.min.css\">
  <link rel=\"stylesheet\" href=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.15.6/styles/github.min.css\">
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/highlight.min.js\"></script>
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/languages/python.min.js\"></script>
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/languages/javascript.min.js\"></script>
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/languages/shell.min.js\"></script>
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/languages/lisp.min.js\"></script>
  <script charset=\"UTF-8\" src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/9.12.0/languages/markdown.min.js\"></script>

  <script type=\"text/javascript\">
  // @license magnet:?xt=urn:btih:1f739d935676111cfff4b4693e3816e664797050&amp;dn=gpl-3.0.txt GPL-v3-or-Later
  <!--/*--><![CDATA[/*><!--*/
       function CodeHighlightOn(elem, id)
       {
         var target = document.getElementById(id);
         if(null != target) {
           elem.classList.add(\"code-highlighted\");
           target.classList.add(\"code-highlighted\");
         }
       }
       function CodeHighlightOff(elem, id)
       {
         var target = document.getElementById(id);
         if(null != target) {
           elem.classList.remove(\"code-highlighted\");
           target.classList.remove(\"code-highlighted\");
         }
       }
      /*]]>*///-->
  // @license-end
  </script>

   <style type=\"text/css\">
   @charset \"UTF-8\";

   body {
       /* Mobile settings */
       font-size: 17px;
       margin-left: 10px;
       margin-right: 10px;

       /* On mobile firefox the browser chrome often takes up the top of the
       screen. I think this is a browser issue but it looks bad, so push the content down. */
       margin-top: 3em;

       /* General settings */
       max-width: 700px;
       line-height: 1.6;
       font-family: sans-serif;

       /* Font smoothing */
       -moz-osx-font-smoothing: grayscale;
       -webkit-font-smoothing: antialiased;
   }

   /* Override the mobile settings for a bigger screen size. */
   @media (min-width: 701px) {
       body {
           margin-left: auto;
           margin-right: auto;
           margin-top: 0;
       }
   }

   /* Heading styles. h1 has a smaller relative top margin */
   h1 {
       margin-bottom: 0;
       margin-top: 2em;
       line-height: 1.1;
       font-weight: normal;

       /* Special styling for h1 */
       border-bottom: 2px solid black;
       padding-bottom: 0.5em;
   }
   h2, h3, h4, h5, h6 {
       margin-bottom: 0;
       margin-top: 3em;
       line-height: 1.1;
       font-weight: normal;
   }

   /* The org-mode section numbers in headers are made less prominent */
   .section-number-1, .section-number-2, .section-number-3 {
       font-family: monospace;
       font-size: smaller;
   }

   #root span {
       font-size: 2em;
       display: inline-block;
       margin-top: 1em;
       color: black !important;
   }

   /* Add margin below the nav links */
   #header-sitemap {
       margin-bottom: 2em;
   }

   img, video {
       margin-top: 1em;
       margin-bottom: 1em;
       display: block;  /* So the top/bottom margins aren't double-counted */
       max-width: 90%;
   }

   /* By default there's no spacing between list items, which is less readable IMO */
   li {
       margin-top: 1em;
       margin-bottom: 1em;
   }

   /* Don't show the HOME / UP links that org-mode generates */
   #org-div-home-and-up { display: none; }

   /* Org tags */
   .red {background-color: #af7575;}
   .amber {background-color: #efd8a1;}
   .green {background-color: #bcd693;}
   .blue {background-color: #afd7db;}


   /* Make the timestamp smaller */
   .timestamp {
       font-family: monospace;
       font-size: smaller;
   }

   /* Basic table styling */
   td, th {
       padding: 0.5em;
       vertical-align: top;
       text-align: left;
       background-color: #f9f9f9;
       font-size: smaller;
   }

   /* For the sitemap we don't use the normal table styling */
   .sitemap td, .sitemap th {
       background-color: transparent;
       padding-bottom: 1em;
       padding-left: 0;
       font-size: inherit;
       line-height: 1.1;
   }

   /* Make sure there isn't any weird padding in the nav */
   #header-sitemap td {
       padding-top: 0;
       padding-bottom: 0;
   }

   /* Make sure there isn't any weird padding in the nav */
   #footer-sitemap td {
       padding-top: 0;
       padding-bottom: 1em;
   }

   hr {
       margin-bottom: 2em;
   }

   /* This is copied from the hljs code blocks - it makes the pre blocks consistent. */
   pre {
       padding: 0.5em;
       color: #333;
       background: #f8f8f8;
       overflow-x: auto;
       display: block;

       /* Lower line-height than main prose */
       line-height: 1.3;
   }

   code {
       /* Inline code uses the same red colour from hljs github theme */
       color: #d14;
       background-color: #f8f8f8;

       /* Make sure pre elements don't cause the page to extend on mobile */
       overflow-wrap: anywhere;

       /* Lower line-height than main prose */
       line-height: 1.3;
   }

   /* Use a smaller font size for code blocks so there's less horizontal scrolling */
   pre > code, pre {
       font-size: smaller;
   }

   /* Indent code blocks, tables */
   pre, .hljs, table, img, video {
       margin-left: 1em;
       margin-right: 1em;
   }

   /* For the sitemap, we don't indent */
   table.sitemap {
       margin-left: 0;
       margin-right: 0;
   }

   /* Links use the same blue colour from hljs github theme */
   a {
       color: #0086b3;
   }

   /* Add a left border to quotes */
   blockquote {
       border-left: 2px solid black;
       padding-left: 0.5em;
   }

   /* Definition list terms can be bold */
   dt {
       font-weight: bold;
   }
   </style>

  <script type=\"text/javascript\">
  const init = () => {
      hljs.initHighlighting();
  }
  window.addEventListener('load', init, false );
  </script>"))

(use-package org-bullets
  :straight nil
  :load-path "vendor/org-bullets"
  :hook ((org-mode . org-bullets-mode))
  :custom
  (org-bullets-bullet-list '("■"
                             "▣"
                             "▢"
                             "▷"
                             "▹"
                             "*"
                             "*"
                             "*"
                             )))

(use-package org-super-agenda)

(use-package org-fancy-priorities
  :straight nil
  :load-path "vendor/org-fancy-priorities"
  :commands (org-fancy-priorities-mode))

(use-package ox-rss
  :straight nil
  :load-path "vendor/ox-rss"
  :after (ox-publish)
  :demand t)

(use-package ob-restclient
  :commands (org-babel-execute:restclient))

(use-package ox-org :after (ox) :demand t :straight nil)

(use-package edit-indirect
  :straight nil
  :load-path "vendor/edit-indirect"
  :commands (edit-indirect-region edit-indirect-commit))

(use-package emacs
  :config
  ;; Don't ask for confirmation on narrow-to-region
  (put 'narrow-to-region 'disabled nil)

  (defvar md/narrow-dwim-enable-org-clock nil
    "When true, md/narrow-dwim will start/stop the clock for narrowed org subtrees")

  (defun md/narrow-dwim (p)
    "Widen if buffer is narrowed, narrow-dwim otherwise.
  Dwim means: region, org-src-block, org-subtree, or
  defun, whichever applies first. Narrowing to
  org-src-block actually calls `org-edit-src-code'.

  With prefix P, don't widen, just narrow even if buffer
  is already narrowed."
    (interactive "P")
    (cond ((and (buffer-narrowed-p) (not p))
           (progn
             (when
                 (and md/narrow-dwim-enable-org-clock
                      (string= major-mode "org-mode")
                      (org-clock-is-active))
               (org-clock-out nil t))
             (widen)))
          ((region-active-p)
           (edit-indirect-region (region-beginning) (region-end) t))
          ((bound-and-true-p edit-indirect--overlay)
           (edit-indirect-commit))
          ((bound-and-true-p org-src-mode)
           (org-edit-src-exit))
          ((derived-mode-p 'org-mode)
           (cond ((ignore-errors (org-edit-src-code) t))
                 ((ignore-errors (org-narrow-to-block) t))
                 (t (progn
                      (org-narrow-to-subtree)
                      (when (and md/narrow-dwim-enable-org-clock
                                 (not (org-clock-is-active)))
                        (org-clock-in))))))
          ((derived-mode-p 'latex-mode)
           (LaTeX-narrow-to-environment))
          ((derived-mode-p 'restclient-mode)
           (restclient-narrow-to-current))
          (t (narrow-to-defun))))

  (defun md/narrow-to-region-indirect (start end)
    "Restrict editing in this buffer to the current region, indirectly."
    (interactive "r")
    (deactivate-mark)
    (let ((buf (clone-indirect-buffer nil nil)))
      (with-current-buffer buf
        (narrow-to-region start end))
      (switch-to-buffer buf)))

  :md/bind ((:map (md/leader-map)
                  ("n" . narrow-map))
            (:map (narrow-map)
                  ;; Not strictly narrowing, but related
                  ("F" . org-babel-pop-to-session)
                  ("i" . org-tree-to-indirect-buffer)

                  ("v" . md/narrow-to-region-indirect)
                  ("f" . md/narrow-dwim)
                  ("r" . narrow-to-region))))

(use-package vertico
  :demand t
  :after (evil)
  :custom
  (vertico-count 7 "Items displayed, defaults to 10")
  :config
  (vertico-mode 1)
  :md/bind ((:map (vertico-map)
              ;; Make C-l and C-j behave similar to what I'm used to from my Helm setup
              ("C-l" . vertico-insert)
              ("C-j" . evil-delete-backward-word)
              ;; If the output is grouped, I can use this to cycle the groups. This is easier
              ;; than using consult narrowing.
              ("C-k" . vertico-next-group))))

(use-package orderless
  :demand t
  :custom
  (completion-styles '(orderless basic) "Use orderless but fall back to Emacs' 'basic' completion if it doesn't work")
  (completion-category-overrides '((file (styles basic partial-completion))) "Orderless docs recommend this for handling Tramp properly."))

(use-package marginalia
  :init

  (defun md/marginalia-annotate-buffer (cand)
    "My version of annotations for buffers. Includeds the project name, which for
some reason marginalia doesn't do by default."
    (when-let* ((buffer (get-buffer cand)))
      (let ((project-name (when-let* ((project (project-current nil (buffer-local-value 'default-directory buffer))))
                            (file-name-nondirectory (directory-file-name (project-root project))))))
        (marginalia--fields
         (project-name :face 'marginalia-symbol :truncate 30)
         ((marginalia--buffer-status buffer))
         ((marginalia--buffer-file buffer) :truncate -0.5 :face 'marginalia-file-name)))))

  :config
  ;; project-buffer is the category used by `project-switch-to-buffer'.
  (dolist (category '(buffer project-buffer))
    (add-to-list 'marginalia-annotators
                 `(,category md/marginalia-annotate-buffer builtin none)))
  (marginalia-mode 1)
  :custom
  (marginalia-field-width 160 "Increase the width from 80 to see more info"))

(use-package consult
  :after (evil)
  :init
  (defun md/list-applications ()
    "List applications installed in /usr/share. Linux only."
    (require 'dash)
    (-map
     (lambda (item)
       (s-chop-suffix ".desktop" item))
     (-filter (lambda (d) (not (or (string= d ".") (string= d ".."))))
              (directory-files "/usr/share/applications"))))

  (defun md/gtk-launch (program-name)
    "Use gtk-launch to run a program."
    (shell-command (concat "gtk-launch " program-name " >/dev/null 2>&1 & disown") nil nil))

  (defun md/consult-launch ()
    "Alfred-like task launcher - type the program name and run it from within
    Emacs. I use this to start programs with exwm."
    (interactive)
    (consult--read
     (md/list-applications)
     :category 'md/program
     :prompt "Program: "
     :state (lambda (action cand)
              (when (and cand (eq action 'return))
                (md/gtk-launch cand)))))

  ;; [2024-02-28] Use consult to improve C-o -- taken from
  ;; https://github.com/emacs-evil/evil-collection/blob/master/modes/consult/evil-collection-consult.el
  (defun evil-collection-consult-jump-list ()
    "Jump to a position in the evil jump list."
    (interactive)
    (consult-global-mark
     (delq nil (mapcar (lambda (jump)
                         (let ((mark (car jump)))
                           (when (markerp mark)
                             mark)))
                       (ring-elements (evil--jumps-get-window-jump-list))))))

  (defun md/consult-diff-hunks-git-command (git-command-string)
    "Jump between all current diff hunks with preview, using consult.
GIT-COMMAND-STRING is the git command that produces the diff.
Disclaimer -- seems to work but written quickly with GPT."
    (let* ((vertico-sort-function nil)
           (git-root (vc-root-dir))
           (diff-output (shell-command-to-string git-command-string))
           (lines (split-string diff-output "\n" t))  ; `t` to omit null strings from results
           (current-file "")
           (hunks '()))
      ;; Parse diff output to extract file names and hunks
      (dolist (line lines)
        (cond ((string-match "^diff --git a/\\(.*\\) b/\\(.*\\)" line)
               (setq current-file (expand-file-name (match-string 2 line) git-root)))
              ((string-match "^@@ -\\([0-9]+\\),?\\([0-9]*\\) \\+\\([0-9]+\\),?\\([0-9]*\\) @@\\(.*\\)" line)
               (let* ((line-number (match-string 3 line))
                      (deleted (if (> (length (match-string 2 line)) 0)
                                   (string-to-number (match-string 2 line))
                                 (if (equal (match-string 2 line) "") 1 0)))
                      (added (if (> (length (match-string 4 line)) 0)
                                 (string-to-number (match-string 4 line))
                               (if (equal (match-string 4 line) "") 1 0)))
                      (change-type (cond ((and (> added 0) (> deleted 0)) 'diff-changed)
                                         ((> added 0) 'diff-added)
                                         ((> deleted 0) 'diff-removed)
                                         (t 'diff-changed)))  ; Default to 'diff-changed' for any other unforeseen cases
                      (rest-of-line (match-string 5 line))
                      (formatted-line (format "%s:%s%s%s" current-file line-number
                                              (if (> added 0) (format " +%d" added) "")
                                              (if (> deleted 0) (format " -%d" deleted) ""))))
                 (put-text-property 0 (length formatted-line) 'face change-type formatted-line)
                 (setq hunks (append hunks
                                     (list (cons (format "%s %s" formatted-line rest-of-line)
                                                 (cons current-file (string-to-number line-number))))))))))
      ;; Use consult to select and navigate to hunks
      (if hunks
          (consult--read hunks
                         :prompt "Select hunk: "
                         :lookup #'consult--lookup-cdr
                         :category 'file
                         ;; If transform if t then this must return the item. If nil,
                         ;; must return the group name. We naively just split on a colon
                         ;; character, assuming it won't be included in the file path.
                         :group (lambda (cand transform)
                                  (if transform
                                      (mapconcat 'identity (cdr (split-string cand ":" t)) ":")
                                    (car (split-string cand ":"))))
                         :state (lambda (action entry)
                                  (when entry
                                    (let ((file (car entry))
                                          (line-number (cdr entry)))
                                      (find-file file)
                                      (goto-char (point-min))
                                      (forward-line (1- line-number))
                                      (recenter-top-bottom 10)
                                      ;; Don't popup the hunk if it's added as I can see that from the buffer contents
                                      (when (and git-gutter-mode
                                                 (not (eq (git-gutter-hunk-type
                                                           (git-gutter:search-here-diffinfo git-gutter:diffinfos))
                                                          'added)))
                                        (condition-case nil
                                            ;; Popup in buffer overlay
                                            (md/with-display-buffer-alist
                                             '("*\\(git-gutter:diff\\)"
                                               (md/display-buffer-in-overlay-margin))
                                            (call-interactively 'git-gutter:popup-hunk))
                                          (error nil)))))
                                      ;; Kill windows when done
                                      (when (eq action 'return)
                                        (quit-windows-on git-gutter:popup-buffer))
                                      ))))
        (message "No matches"))

  (defun md/consult-diff-hunks ()
    (interactive)
    (md/consult-diff-hunks-git-command "git diff --no-color -U0"))

  (defun md/consult-diff-cached-hunks ()
    (interactive)
    (md/consult-diff-hunks-git-command "git diff --no-color -U0 --cached"))

  (defun md/consult-ripgrep-dwim ()
    "Wrapper around consult-ripgrep, supporting a couple of different call modes.

project: search the project.

dir: search only the current directory.

python packages: choose a python module directory or file, and search
within that. This is useful as I don't see a way to reliably and
efficiently achieve the same thing with pyright.

consult-line-multi: call consult-line-multi to search all open project buffers"
    (interactive)
    (let* ((choices '("project" "dir" "python packages" "consult-line-multi"))
           (selection (completing-read "Select ripgrep type: " choices nil t)))
      (pcase selection
        ("project" (consult-ripgrep))  ;; Run consult-ripgrep with default project scope
        ("dir" (consult-ripgrep default-directory))  ;; Run consult-ripgrep in the current directory
        ("consult-line-multi" (call-interactively 'consult-line-multi))
        ("python packages"
         (let* ((packages (md/find-python-packages))
                (selected (completing-read "Select python package: " packages nil t)))
           (cond
            ((and selected (file-directory-p selected))
             ;; Directories can be passed straight to ripgrep
             (let ((consult-ripgrep-args (concat consult-ripgrep-args " --no-ignore")))
               (consult-ripgrep selected)))  ;; Run consult-ripgrep in the selected package directory
            ;; Files need to be passed as a list
            ((and selected (file-exists-p selected))
             (consult-ripgrep (list (shell-quote-argument selected))))  ;; Run consult-ripgrep on the single file
            (t
             (message "Selected item does not exist or is not accessible"))))))))

  (defun md/consult-find-dwim ()
    "Like `md/consult-ripgrep-dwim', but for finding files."
    (interactive)
    (let* ((choices '("project" "dir" "python packages"))
           (selection (completing-read "Select find type: " choices nil t)))
      (pcase selection
        ("project" (project-find-file))
        ("dir"
         (let ((consult-fd-args (append consult-fd-args '("--no-ignore"))))
           (consult-fd default-directory)))
        ("python packages"
         (let* ((packages (md/find-python-packages))
                (selected (completing-read "Select python package: " packages nil t)))
           (cond
            ((and selected (file-directory-p selected))
             ;; Directories can be passed straight to fd
             (let ((consult-fd-args (append consult-fd-args '("--no-ignore"))))
               (consult-fd selected)))
            ;; Files are already files, so open them
            ((and selected (file-exists-p selected))
             (find-file selected))
            (t
             (message "Selected item does not exist or is not accessible"))))))))

  :config
  (consult-customize
   ;; Disable preview when switching buffers
   consult-buffer :preview-key nil)

  ;; Populate an initial value for consult-line, as this doesn't happen by default
  ;; consult-line :initial (thing-at-point 'symbol))
  :md/bind ((:map (md/leader-map)
                  ("gd" . md/consult-diff-hunks)
                  ("gc" . md/consult-diff-cached-hunks)
                  ("p" . consult-buffer)
                  ("jp" . consult-project-buffer)  ; project-file-file just works by default, this is separate
                  ("jF" . md/consult-find-dwim)  ;; Search packages and other places
                  ("/" . consult-line)
                  ("j/" . md/consult-ripgrep-dwim)  ;; I have a few different uses for consult-ripgrep
                  ("." . consult-imenu)) ; See eglot section for consult-eglot-symbols, bound to j.
            (:map (global-map . normal)
                  ("C-o" . evil-collection-consult-jump-list))
            (:map (consult-narrow-map)
                  ;; This shows the support "narrow" keys for this completion
                  ("?" . consult-narrow-help)))

  :custom
  (completion-in-region-function #'consult-completion-in-region "Use consult for completion")
  (xref-show-xrefs-function #'consult-xref "Use consult to show xrefs, ie. when looking for references to a symbol")
  (xref-show-definitions-function #'consult-xref "Use consult to select xref definitions when there are more than one")
  (consult-narrow-key "<" "Used to narrow results to a particular type, eg. functions, files")
  (consult-async-min-input 1 "Run async commands like consult-eglot-symbols sooner than the default of 3 keys"))

(use-package xclip
  :config
  (xclip-mode 1))

(use-package helpful
  :defer t
  :after (eldoc evil)
  :init
  (defun md/help-at-point-dwim ()
    "Open help buffer for the thing at point.

In some modes, the best thing we have will be the eglot symbol hover for its
eldoc integration. For emacs-lisp mode we use the helpful-at-point function."
    (interactive)
    (cond ((eq major-mode 'emacs-lisp-mode)
           (call-interactively 'helpful-at-point))
          ((and (featurep 'eglot) (eglot-current-server))
           (md/eglot-helpful))
          (t
           (call-interactively 'eldoc)
           (switch-to-buffer (eldoc-doc-buffer)))))

  :md/bind ((:map (help-map)
                  ("v" . helpful-variable)
                  ("f" . helpful-function)
                  ("k" . helpful-key)
                  ("c" . helpful-command)
                  ("m" . helpful-macro)
                  ("M" . describe-mode))  ; This is "m" by default.
            (:map (evil-normal-state-map)
                  ("gh" . md/help-at-point-dwim))
            (:map (helpful-mode-map . normal)
                  ("q" . md/quit-and-kill-window))))

(use-package free-keys
  :straight nil
  :load-path "vendor/free-keys"
  :commands (free-keys)
  :defer t
  :md/bind ((:map (help-map)
               ("@" . free-keys))))

(use-package eyebrowse
  :demand t

  :init
  (defvar splitscreen/zoomed-p nil)
  (defun splitscreen/toggle-zoom ()
    "Toggle buffer-maximising within this eyebrowse tab. Replicates the
   tmux zoom feature that expands a single pane."
    (interactive)
    (when (window-parameter nil 'no-delete-other-windows)
      (user-error "Can't zoom this window"))
    ;; Windows that survive delete-other-windows, like the project tree, don't count
    (if (= 1 (length (seq-remove (lambda (w) (window-parameter w 'no-delete-other-windows))
                                 (window-list))))
        (when (and (get-register (eyebrowse--get 'current-slot))
                   splitscreen/zoomed-p)
          (progn
            (setq-local splitscreen/zoomed-p nil)
            (jump-to-register (eyebrowse--get 'current-slot))))
      (progn
        (window-configuration-to-register (eyebrowse--get 'current-slot))
        (setq-local splitscreen/zoomed-p t)
        (delete-other-windows))))

  (defun splitscreen/reset-zoom (fn &rest args)
    "Ensure when a slot is closed, we forget the zoom for that slot."
    (apply fn args)
    (set-register (eyebrowse--get 'current-slot) nil))

  (defun md/eyebrowse-status (fn &rest args)
    "Advice to message the eyebrowse status after calling FN with ARGS.
I prefer this to putting it in the mode-line, because eyebrowse is a
slot/window-level thing, not buffer-level."
    (apply fn args)
    (message (format "%s" (eyebrowse-mode-line-indicator))))

  :custom
  (eyebrowse-wrap-around t "Allow cycling forever")
  (eyebrowse-mode-line-separator " " "Use space instead of comma in the mode-line")
  (eyebrowse-mode-line-left-delimiter "" "Remove the square brackets in the mode-line")
  (eyebrowse-mode-line-right-delimiter "" "Remove the square brackets in the mode-line")
  (eyebrowse-mode-line-style t "Always show this in the mode line (Although, I modify the mode-line separately so this is redundant unless I disable that)")
  (eyebrowse-new-workspace t "The new workspace should show the scratch buffer initally")

  :md/bind ((:map (splitscreen/prefix)
                  ("c" . eyebrowse-create-window-config)
                  ("n" . eyebrowse-next-window-config)
                  ("p" . eyebrowse-prev-window-config)
                  ("X" . eyebrowse-close-window-config)
                  ("o" . splitscreen/toggle-zoom)))
  :config

  ;; Add advice to handle my zoom feature with eyebrose
  (advice-add 'eyebrowse-close-window-config :around 'splitscreen/reset-zoom '((name . "splitscreen")))

  ;; Add advice to show status in echo area when I change eyebrowse state
  (advice-add 'eyebrowse-next-window-config :around 'md/eyebrowse-status '((name . "md/eyebrowse-status")))
  (advice-add 'eyebrowse-prev-window-config :around 'md/eyebrowse-status '((name . "md/eyebrowse-status")))
  (advice-add 'eyebrowse-close-window-config :around 'md/eyebrowse-status '((name . "md/eyebrowse-status")))
  (advice-add 'eyebrowse-create-window-config :around 'md/eyebrowse-status '((name . "md/eyebrowse-status")))

  (eyebrowse-mode 1))

(use-package ghostel
  ;; Explicit recipe: my local straight recipe repositories predate ghostel
  :straight (ghostel :type git :host github :repo "dakra/ghostel"
                     :files ("lisp/*.el" "etc"))
  :defer t
  :after (evil)
  :init
  (defun md/ghostel-mode-hook ()
    "Remove the margins for more efficient side-window display"
    (evil-emacs-state)
        (setq left-margin-width 0))

  (defun md/run-in-ghostel-buffer (buffer-name command)
    "Run the given command in the given buffer. Ideally this would
also return the output of the command but for long-running stuff
that gets complicated"
    (with-current-buffer buffer-name
      (ghostel-send-key "u" "ctrl")
      (sleep-for 0.2) ;; allow line to clear
      (ghostel-send-string command)
      (ghostel-send-key "return")))

  (defun md/ghostel-command ()
    "Prompt for a command and run it in my default ghostel buffer"
    (interactive)
    (let ((shell-command (read-string "$ " nil 'md/ghostel-history)))
      (unless (get-buffer "*ghostel*")
        (ghostel))
      (switch-to-buffer "*ghostel*")
      (evil-emacs-state)
      (md/run-in-ghostel-buffer "*ghostel*" shell-command)))

  (defun md/ghostel-toggle ()
    "Display or start a ghostel buffer, or hide it if it's already visible."
    (interactive)
    (let ((ghostel-buffer (get-buffer "*ghostel*")))
      (if ghostel-buffer
          (if (get-buffer-window ghostel-buffer)
              (delete-window (get-buffer-window ghostel-buffer))
            (progn
              (switch-to-buffer ghostel-buffer)
              ;; Go to normal state so it's easy to read the buffer and close it
              (evil-normal-state)))
        (ghostel))))

  :config
  (evil-set-initial-state 'ghostel-mode 'emacs)
  ;; Take the ANSI colours from the term-color faces, which gruvbox themes. The
  ;; theme has one shade per colour, so bright matches normal
  (require 'term)
  (dolist (color '("black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"))
    (let ((spec `((t :inherit ,(intern (concat "term-color-" color))))))
      (custom-set-faces
       `(,(intern (concat "ghostel-color-" color)) ,spec)
       `(,(intern (concat "ghostel-color-bright-" color)) ,spec))))
  :hook ((ghostel-mode . md/ghostel-mode-hook))
  :md/bind ((:map (md/leader-map)
                  (";v" . md/ghostel-toggle)
                  (";V" . md/ghostel-command))
            (:map (ghostel-semi-char-mode-map)
                  ("C-<SPC>" . md/leader-map)
                  ("C-w" . splitscreen/prefix))
            (:map (ghostel-mode-map . normal)
                  ("q" . quit-window)
                  ("gk" . ghostel-previous-prompt)
                  ("gj" . ghostel-next-prompt)))
  :custom
  (ghostel-module-auto-install 'ask "Don't fetch a prebuilt binary without asking")
  ;; The defaults, minus C-u so it reaches the shell, plus C-l and M-o
  (ghostel-keymap-exceptions '("C-c" "C-x" "C-h" "C-l" "M-x" "M-o" "M-:" "C-\\"))
  (ghostel-max-scrollback (* 10 1024 1024) "In bytes, roughly 10000 lines"))

(use-package elfeed
  :defer t
  :after (evil)

  :init
  (defun md/elfeed-search-toggle-unread ()
    (interactive)
    (elfeed-search-toggle 'unread))

  (defun md/elfeed-search-toggle-hide ()
    (interactive)
    (elfeed-search-toggle 'hidden))

  (defun md/elfeed-search-toggle-starred ()
    (interactive)
    (elfeed-search-toggle 'starred))

  :config
  ;; Automatically remove the "unread" flag from anything older than 1 month
  (add-hook 'elfeed-new-entry-hook
            (elfeed-make-tagger :before "1 month ago"
                                :remove 'unread))

  ;; Default to emacs state so I can override bindings
  (evil-set-initial-state 'elfeed-search-mode 'emacs)
  (md/make-keymap-noop elfeed-search-mode-map)
  (evil-set-initial-state 'elfeed-show-mode 'emacs)
  (md/make-keymap-noop elfeed-show-mode-map)

  :custom
  (elfeed-search-title-max-width 110 "Truncate title width")
  (elfeed-search-filter "@2-weeks-ago -hidden !ojwtech" "Default search filter")

  :md/bind ((:map (md/leader-map)
                  ("R" . elfeed))

            (:map (elfeed-search-mode-map)
                  ("SPC" . md/leader-map)
                  ("C-h" . help-map)
                  ("q" . quit-window)
                  ("j" . evil-next-visual-line)
                  ("n" . evil-next-visual-line)
                  ("C-n" . evil-next-visual-line)
                  ("k" . evil-previous-visual-line)
                  ("p" . evil-previous-visual-line)
                  ("C-p" . evil-previous-visual-line)
                  ("C-f" . evil-scroll-page-down)
                  ("C-b" . evil-scroll-page-up)
                  ("C-d" . evil-scroll-down)
                  ("l" . elfeed-search-show-entry)
                  ("o" . elfeed-search-browse-url)
                  ("r" . revert-buffer)
                  ("R" . elfeed-search-fetch)
                  ("|" . elfeed-search-clear-filter)
                  ("/" . elfeed-search-set-filter)
                  ("g" . elfeed-search-first-entry)
                  ("G" . elfeed-search-last-entry)
                  ("u" . md/elfeed-search-toggle-unread)
                  ("H" . md/elfeed-search-toggle-hide)
                  ("s" . md/elfeed-search-toggle-starred))

            (:map (elfeed-show-mode-map)
                  ("h" . kill-current-buffer)
                  ("q" . kill-current-buffer)
                  ("SPC" . md/leader-map)
                  ("C-h" . help-map)
                  ("n" . evil-next-visual-line)
                  ("C-n" . evil-next-visual-line)
                  ("C-p" . evil-previous-visual-line)
                  ("C-f" . evil-scroll-page-down)
                  ("C-b" . evil-scroll-page-up)
                  ("C-d" . evil-scroll-down)
                  ("o" . elfeed-show-visit)
                  ("l" . elfeed-show-next-link)
                  ("j" . evil-next-visual-line)
                  ("k" . evil-previous-visual-line)
                  ("w" . evil-forward-word-begin)
                  ("b" . evil-backward-word-begin))))

(use-package fic-mode
  :straight nil
  :load-path "vendor/fic-mode"
  :hook ((prog-mode . fic-mode))
  :custom
  (fic-highlighted-words '("TODO" "FIX" "FIXME" "BUG" "WARN" "NOTE" "WARNING" "HACK" "NOTE" "ERROR" "MATT" "DEPRECATED" "BREAKPOINT") "")
  (fic-activated-faces '(font-lock-doc-face font-lock-comment-face)))

(use-package gruvbox-theme
  :straight (gruvbox-theme :type git :host github :repo "greduan/emacs-theme-gruvbox"
                           :fork (:host github
                                        :repo "mattduck/emacs-theme-gruvbox"))
  :config
  (unless (md/terminal-daemon-p)
    (md/disable-all-themes)
    (load-theme 'gruvbox-dark-hard t)))

(defvar md/terminal-theme-faces nil
  "Faces that have been overridden by `md/terminal-theme-overrides'.")

(defun md/terminal-theme-set (face &rest attrs)
  "Set FACE attributes and track it for later reset.
Skips faces that don't exist yet (e.g. from lazy-loaded packages)."
  (if (facep face)
      (progn
        (add-to-list 'md/terminal-theme-faces face)
        (apply #'set-face-attribute face nil attrs))
    (message "md/terminal-theme-set: skipping unknown face '%s'" face)))

(defun md/terminal-theme-overrides ()
  "Apply face overrides for the terminal daemon using only ANSI colours.
Can be re-evaluated and re-called to update faces interactively."
  (interactive)
  (when (md/terminal-daemon-p)
    ;; Reset previously overridden faces
    (let ((frame (window-frame)))
      (dolist (face md/terminal-theme-faces)
        (face-spec-recalc face frame)))
    (setq md/terminal-theme-faces nil)

    ;; Default
    (md/terminal-theme-set 'italic :slant 'normal)
    (md/terminal-theme-set 'bold-italic :slant 'normal)
    (md/terminal-theme-set 'default :foreground "brightwhite" :background "black")
    (md/terminal-theme-set 'cursor :background "white")
    (md/terminal-theme-set 'fringe :background "black")
    (md/terminal-theme-set 'hl-line :background "brightblack")
    (md/terminal-theme-set 'region :background "brightblack" :foreground "black" :slant 'normal :bold nil)
    (md/terminal-theme-set 'secondary-selection :background "brightblack")
    (md/terminal-theme-set 'minibuffer-prompt :foreground "green" :bold nil)
    (md/terminal-theme-set 'vertical-border :foreground "brightblack")
    (md/terminal-theme-set 'link :foreground "blue" :underline t)
    (md/terminal-theme-set 'shadow :foreground "brightblack")

    ;; Built-in syntax
    (md/terminal-theme-set 'font-lock-keyword-face :foreground "blue")
    (md/terminal-theme-set 'font-lock-builtin-face :foreground "brightblue")
    (md/terminal-theme-set 'font-lock-constant-face :foreground "brightyellow" :bold t)
    (md/terminal-theme-set 'font-lock-type-face :foreground "magenta")
    (md/terminal-theme-set 'font-lock-string-face :foreground "brightwhite" :slant 'italic)
    (md/terminal-theme-set 'font-lock-function-name-face :foreground "brightblue")
    (md/terminal-theme-set 'font-lock-variable-name-face :foreground "white")
    (md/terminal-theme-set 'font-lock-comment-face :foreground "brightblack" :slant 'italic)
    (md/terminal-theme-set 'font-lock-doc-face :foreground "brightblack")
    (md/terminal-theme-set 'font-lock-warning-face :foreground "magenta" :bold t)
    (md/terminal-theme-set 'font-lock-function-call-face :foreground "white")

    ;; fic-mode (TODO/FIXME highlights in comments)
    (md/terminal-theme-set 'fic-face :foreground "brightred" :background nil :bold t :slant 'normal :underline nil :inherit nil)

    ;; Basic faces
    (md/terminal-theme-set 'error :foreground "red")
    (md/terminal-theme-set 'success :foreground "green" :bold t)
    (md/terminal-theme-set 'warning :foreground "magenta")
    (md/terminal-theme-set 'trailing-whitespace :background "red")
    (md/terminal-theme-set 'escape-glyph :foreground "cyan")
    (md/terminal-theme-set 'header-line :background "black" :foreground "white")
    (md/terminal-theme-set 'highlight :background "yellow" :foreground "black" :bold t)
    (md/terminal-theme-set 'match :foreground "black" :background "brightblue")

    ;; Line numbers
    (md/terminal-theme-set 'line-number :foreground "brightblack")
    (md/terminal-theme-set 'line-number-current-line :foreground "red" :bold t)

    ;; show-paren
    (md/terminal-theme-set 'show-paren-match :background "brightblack" :foreground "brightblue" :bold t)
    (md/terminal-theme-set 'show-paren-mismatch :background "red" :foreground "white" :bold t)

    ;; isearch
    (md/terminal-theme-set 'isearch :foreground "black" :background "red")
    (md/terminal-theme-set 'lazy-highlight :foreground "black" :background "yellow")
    (md/terminal-theme-set 'isearch-fail :foreground "white" :background "red")

    ;; Diffs
    (md/terminal-theme-set 'diff-added :foreground "green")
    (md/terminal-theme-set 'diff-removed :foreground "red")
    (md/terminal-theme-set 'diff-changed :foreground "blue")

    ;; Magit
    (md/terminal-theme-set 'magit-diff-added :foreground "green")
    (md/terminal-theme-set 'magit-diff-added-highlight :foreground "green")
    (md/terminal-theme-set 'magit-diff-removed :foreground "red")
    (md/terminal-theme-set 'magit-diff-removed-highlight :foreground "red")
    (md/terminal-theme-set 'magit-diff-context :foreground "white")
    (md/terminal-theme-set 'magit-diff-context-highlight :background "brightblack" :foreground "white")
    (md/terminal-theme-set 'magit-diff-hunk-heading :foreground "white" :background "brightblack")
    (md/terminal-theme-set 'magit-diff-hunk-heading-highlight :foreground "white" :background "brightblack")
    (md/terminal-theme-set 'magit-section-heading :foreground "yellow" :bold t)
    (md/terminal-theme-set 'magit-section-highlight :background "brightblack")
    (md/terminal-theme-set 'magit-branch-local :foreground "brightblue")
    (md/terminal-theme-set 'magit-branch-remote :foreground "green")
    (md/terminal-theme-set 'magit-branch-current :foreground "brightblue" :underline t)
    (md/terminal-theme-set 'magit-hash :foreground "brightblue")
    (md/terminal-theme-set 'magit-log-author :foreground "red")
    (md/terminal-theme-set 'magit-log-date :foreground "cyan")
    (md/terminal-theme-set 'magit-tag :foreground "yellow")
    (md/terminal-theme-set 'magit-dimmed :foreground "brightblack")

    ;; git-gutter
    (md/terminal-theme-set 'git-gutter:modified :foreground "blue" :background "blue")
    (md/terminal-theme-set 'git-gutter:added :foreground "green" :background "green")
    (md/terminal-theme-set 'git-gutter:deleted :foreground "red" :background "red")
    (md/terminal-theme-set 'git-gutter:unchanged :background "black")
    (md/terminal-theme-set 'git-gutter:separator :background "black")

    ;; Outline / org headings
    (md/terminal-theme-set 'outline-1 :foreground "brightblue")
    (md/terminal-theme-set 'outline-2 :foreground "cyan")
    (md/terminal-theme-set 'outline-3 :foreground "green")
    (md/terminal-theme-set 'outline-4 :foreground "yellow" :inherit nil)
    (md/terminal-theme-set 'outline-5 :foreground "red" :inherit nil)
    (md/terminal-theme-set 'outline-6 :foreground "red" :inherit nil)
    (md/terminal-theme-set 'outline-7 :foreground "magenta" :inherit nil)
    (md/terminal-theme-set 'outline-8 :foreground "yellow" :inherit nil)

    ;; Org
    (md/terminal-theme-set 'org-hide :foreground "black")
    (md/terminal-theme-set 'org-block :foreground "white")
    (md/terminal-theme-set 'org-block-begin-line :foreground "brightblack")
    (md/terminal-theme-set 'org-block-end-line :foreground "brightblack")
    (md/terminal-theme-set 'org-link :foreground "magenta" :underline t)
    (md/terminal-theme-set 'org-footnote :foreground "cyan" :underline t)
    (md/terminal-theme-set 'org-ellipsis :foreground "brightblack")
    (md/terminal-theme-set 'org-date :foreground "brightblack" :underline t)
    (md/terminal-theme-set 'org-code :foreground "green")
    (md/terminal-theme-set 'org-tag :foreground "yellow" :bold t)
    (md/terminal-theme-set 'org-todo :foreground "red")
    (md/terminal-theme-set 'org-done :foreground "brightblack")
    (md/terminal-theme-set 'org-headline-done :foreground "brightblack")
    (md/terminal-theme-set 'org-checkbox :foreground "yellow" :bold t)
    (md/terminal-theme-set 'org-table :foreground "white")
    (md/terminal-theme-set 'org-document-title :foreground "blue")
    (md/terminal-theme-set 'org-document-info :foreground "blue")
    (md/terminal-theme-set 'org-agenda-structure :foreground "blue" :bold t :underline t)
    (md/terminal-theme-set 'org-scheduled :foreground "yellow")
    (md/terminal-theme-set 'org-scheduled-today :foreground "brightblue")
    (md/terminal-theme-set 'org-scheduled-previously :foreground "red")
    (md/terminal-theme-set 'org-warning :foreground "red" :bold t)
    (md/terminal-theme-set 'org-drawer :foreground "brightblack" :bold nil)
    (md/terminal-theme-set 'org-special-keyword :foreground "brightblack" :bold nil)

    ;; Markdown
    (md/terminal-theme-set 'markdown-header-face-1 :foreground "brightblue")
    (md/terminal-theme-set 'markdown-header-face-2 :foreground "yellow")
    (md/terminal-theme-set 'markdown-header-face-3 :foreground "magenta")
    (md/terminal-theme-set 'markdown-header-face-4 :foreground "red")
    (md/terminal-theme-set 'markdown-header-face-5 :foreground "green")
    (md/terminal-theme-set 'markdown-header-face-6 :foreground "cyan")

    ;; Project tree
    (md/terminal-theme-set 'md/tree-root :foreground "brightwhite" :background "black")
    (md/terminal-theme-set 'md/tree-directory :foreground "cyan")
    (md/terminal-theme-set 'md/tree-ellipsis :foreground "brightblack")
    (md/terminal-theme-set 'md/tree-guide :foreground "brightblack")
    (md/terminal-theme-set 'md/tree-symbol :foreground "white")
    (md/terminal-theme-set 'md/tree-kind :foreground "brightblack")
    (md/terminal-theme-set 'md/tree-changed :foreground "blue")
    (md/terminal-theme-set 'md/tree-added :foreground "green")

    ;; Mode line
    (md/terminal-theme-set 'mode-line :background "brightwhite" :foreground "black")
    (md/terminal-theme-set 'mode-line-inactive :background "brightblack" :foreground "black")

    ;; Flycheck
    (md/terminal-theme-set 'flycheck-error :underline "red")
    (md/terminal-theme-set 'flycheck-warning :underline "magenta")

    ;; Vertico / completion
    (md/terminal-theme-set 'vertico-current :background "black" :foreground "brightwhite" :bold t)
    (md/terminal-theme-set 'vertico-group-title :foreground "brightblack")
    (md/terminal-theme-set 'vertico-group-separator :foreground "brightblack")

    ;; Orderless match highlights
    (md/terminal-theme-set 'orderless-match-face-0 :foreground "blue" :bold t)
    (md/terminal-theme-set 'orderless-match-face-1 :foreground "magenta" :bold t)
    (md/terminal-theme-set 'orderless-match-face-2 :foreground "green" :bold t)
    (md/terminal-theme-set 'orderless-match-face-3 :foreground "yellow" :bold t)

    ;; Consult
    (md/terminal-theme-set 'consult-line-number :foreground "brightblack")
    (md/terminal-theme-set 'consult-help :foreground "brightblack")

    ;; Marginalia
    (md/terminal-theme-set 'completions-annotations :foreground "brightblack")
    (md/terminal-theme-set 'marginalia-documentation :foreground "brightblack" :inherit nil)
    (md/terminal-theme-set 'marginalia-file-name :foreground "brightblack" :inherit nil)
    (md/terminal-theme-set 'marginalia-file-priv-no :foreground "brightblack")

    ;; Disable cursor blinking
    (blink-cursor-mode -1)

    ;; Evil cursor shapes
    (setq evil-normal-state-cursor 'box)
    (setq evil-insert-state-cursor 'bar)
    (setq evil-visual-state-cursor 'box)
    (setq evil-replace-state-cursor 'bar)
    (setq evil-emacs-state-cursor 'bar)
    (setq evil-operator-state-cursor 'box)

    (setq visible-cursor nil)

    ;; Sync terminal cursor shape after every command
    (add-hook 'post-command-hook #'md/terminal-cursor-sync)))

(defvar md/terminal-cursor--last nil
  "Last cursor shape sent to terminal, to avoid redundant writes.")

(defun md/terminal-cursor-sync ()
  "Send DECSCUSR escape sequence matching current `cursor-type'."
  (let ((seq (pcase cursor-type
               ((or 'bar '(bar . 2) '(bar . 1)) "\e[6 q")
               (_ "\e[2 q"))))
    (unless (equal seq md/terminal-cursor--last)
      (send-string-to-terminal seq)
      (setq md/terminal-cursor--last seq))))

;; Faces that don't exist yet are skipped, so apply again as packages load
(dolist (feature '(magit org markdown-mode))
  (with-eval-after-load feature (md/terminal-theme-overrides)))
(md/terminal-theme-overrides)

(use-package emacs
  :init

  (defun md/first-non-whitespace ()
    " Go to the first non-whitespace character on the current line or the next
couple of lines. This is useful after running the treesit defun movement as it
can put you on a character that isn't actually the start of the defun."
    (interactive)
    (beginning-of-line)
    (when (eolp)  ;; end of line, try line below
      (forward-line)
      (when (eolp)
        (forward-line)))
    (while (and (not (eobp))
                (looking-at-p "\\s-"))
      (forward-char)))

  (defun md/prev-defun ()
    (interactive)
    (beginning-of-line)
    (beginning-of-defun)
    (md/first-non-whitespace))

  (defun md/next-defun ()
    (interactive)
    (beginning-of-defun -1) ;; Goes to the start of next function
    (md/first-non-whitespace))

  :md/bind ((:map (prog-mode-map . motion)
                  ("gk" . md/prev-defun)
                  ("gj" . md/next-defun))))

(use-package go-ts-mode
  :straight nil
  :defer t
  :init
  (defun md/go-format-buffer ()
    (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
      (eglot-format-buffer)))

  (defun md/go-ts-mode-setup ()
    (add-hook 'before-save-hook #'md/go-format-buffer nil t))

  :hook ((go-ts-mode . md/go-ts-mode-setup)
         (go-ts-mode . eglot-ensure)))

(use-package graphql-mode
  :defer t)

(use-package git-commit
  :straight nil ;; part of the magit package, installed above
  :defer 1 ;; Load when idle, ready for commit messages opened by emacsclient
  :config
  (defun md/git-commit-setup ()
    "Basic setup for git-commit mode, eg. to set a fill column"
    (interactive)
    (setq fill-column 70)
    (display-fill-column-indicator-mode)
    (evil-normal-state))

  (add-hook 'git-commit-setup-hook 'md/git-commit-setup)
  (add-hook 'git-commit-setup-hook 'git-commit-setup-flyspell)

  ;; Remove some default hooks that I don't use
  (remove-hook 'git-commit-setup-hook 'git-commit-save-message)
  (remove-hook 'git-commit-setup-hook 'git-commit-setup-changelog-support)
  (remove-hook 'git-commit-setup-hook 'git-commit-setup-auto-fill)
  (remove-hook 'git-commit-setup-hook 'git-commit-propertize-diff)

  (global-git-commit-mode 1))

(defvar-local md/git-history-file-name nil)

(use-package git-gutter
  :demand t
  :init
  (defun md/maybe-git-gutter-mode ()
    "Unless file is too big, enter git-gutter mode (when in git dir)"
    (interactive)
    (when (and (< (count-lines (point-min) (point-max)) 1500)
               (not (eq major-mode 'org-mode)))
      (if (string= "git" (downcase (format "%s" (vc-backend
                                                 (buffer-file-name
                                                  (current-buffer))))))
          (git-gutter-mode 1))))
  (add-hook 'find-file-hook 'md/maybe-git-gutter-mode)

  :custom
  (git-gutter:ask-p nil "Don't ask for confirmation of gadd")
  (git-gutter:modified-sign "~" "Use format I initially got used to in the vim version")
  (git-gutter:added-sign "+")
  (git-gutter:deleted-sign "-")
  (git-gutter:unchanged-sign " ")
  (git-gutter:always-show-separator t)
  (git-gutter:separator-sign " " "Ensure there's some space between the gutter column and the code")

  :config

  (defun md/git-gutter-next-hunk ()
    (interactive)
    (call-interactively 'git-gutter:next-hunk)
    (evil-scroll-line-to-top nil)
    (call-interactively 'md/git-gutter-popup-hunk-overlay))

  (defun md/git-gutter-previous-hunk ()
    (interactive)
    (call-interactively 'git-gutter:previous-hunk)
    (evil-scroll-line-to-top nil)
    (call-interactively 'md/git-gutter-popup-hunk-overlay))

  (defun md/get-vc-root-dir (file-path)
    "Get the version control root directory for the given FILE-PATH. Using this so
  I can get the git directory when I'm not in that project."
    (let* ((backend (vc-responsible-backend file-path)))
      (if backend
          (vc-call-backend backend 'root file-path)
        (error "No version control for this file"))))

  (defun md/git-file-history ()
    "Show a consult list of the git log history for the current file.
On preview/action, open the file contents in a readonly buffer, and use
git-gutter to show which lines were added/changed/removed."
    (interactive)
    (when (or md/git-history-file-name (and buffer-file-name (vc-root-dir)))
      (let* ((file (or md/git-history-file-name (buffer-file-name)))
             (original-mode major-mode)
             (original-point (point))
             (git-root (md/get-vc-root-dir file))
             (relative-file (file-relative-name file git-root))
             ;; Update log-cmd to include commit hash, date, relative date, author, and message
             (log-cmd (format "git log --pretty=format:'%%h %%ad (%%ar) | %%an | %%s' --date=iso -- %s"
                              (shell-quote-argument file)))
             (log-entries (split-string (shell-command-to-string log-cmd) "\n" t))
             ;; Construct list of (display-string . commit-hash) pairs
             (colored-entries (mapcar (lambda (entry)
                                        (let* ((parts (split-string entry "\\s-+|\\s-+"))
                                               (hash-and-date (nth 0 parts))
                                               (author (nth 1 parts))
                                               (message (string-trim (nth 2 parts)))
                                               ;; Further split the hash-and-date part
                                               (hash (car (split-string hash-and-date)))
                                               (date-part (string-join (cdr (split-string hash-and-date)) " ")))
                                          ;; Construct display string and store commit hash in pair
                                          (cons (concat (propertize hash 'face 'font-lock-builtin-face)
                                                        " "
                                                        (propertize date-part 'face 'font-lock-string-face)
                                                        " | "
                                                        (propertize author 'face 'font-lock-keyword-face)
                                                        " | "
                                                        (propertize message 'face 'font-lock-variable-name-face))
                                                hash)))
                                      log-entries)))

        (consult--read (mapcar #'car colored-entries)
                       :prompt "Select commit: "
                       :sort nil
                       :require-match nil
                       ;; The :state function handles both preview and final selection
                       :state (lambda (action chosen-entry)
                                (when chosen-entry
                                  (let ((commit-hash (cdr (assoc chosen-entry colored-entries))))
                                    (md/do-git-file-history commit-hash file relative-file original-mode action original-point))))))))

  (defun md/do-git-file-history (commit-hash file relative-file original-mode action original-point)
    "Open or preview RELATIVE-FILE as of COMMIT-HASH, in ORIGINAL-MODE.
Restores the cursor as close as possible to the ORIGINAL-POINT."
    (let* ((buffer-name
            (if (eq action 'preview)
                "*md/git-timemachine-preview*"
              (format "*md/git-timemachine %s*" relative-file)))
           (git-root (locate-dominating-file relative-file ".git"))
           (original-line-content (thing-at-point 'line t)))
      (with-current-buffer (get-buffer-create buffer-name)
        (setq-local default-directory git-root)
        (setq buffer-read-only nil)
        (erase-buffer)
        ;; Fetch and insert the file content for the given commit
        (message default-directory)
        (insert (shell-command-to-string
                 (format "git --no-pager show %s:%s" commit-hash (shell-quote-argument relative-file))))
        ;; Apply the original major mode
        (funcall original-mode)
        (setq buffer-read-only t)
        ;; Restore the cursor position (or as close as possible)
        (pop-to-buffer (current-buffer))
        (goto-char (min original-point (point-max)))
        (recenter)
        ;; Naive attempt to look at the same place in the file: try to match the
        ;; current line. Won't work when there are duplicates.
        (if (search-forward original-line-content nil t)
            (recenter)
          (if (search-backward original-line-content nil t)
              (recenter)))

        ;; Git-gutter stuff
        (let ((inhibit-read-only t)
              (diff-results nil))
          (with-temp-buffer
            ;; Run git diff command and insert output into the temp buffer
            (setq-local default-directory git-root)
            (process-file "git" nil (current-buffer) nil
                          "--no-pager" "-c" "diff.autorefreshindex=0"
                          "diff" "--no-color" "--no-ext-diff" "-U0"
                          (format "%s^" commit-hash) commit-hash "--" relative-file)
            (setq diff-results (git-gutter:process-diff-output (current-buffer))))

          ;; Use the diff result to apply git-gutter
          (git-gutter:update-diffinfo diff-results)
          (git-gutter)
          (setq md/git-history-file-name file)
          ))))

  (defun md/git-gutter-popup-hunk-overlay ()
    "Check if the current line has changed, and if so, call `git-gutter:popup-hunk`."
    (interactive)
    ;; Check diffinfos rather than git-gutter-mode, as this way it catches my history function
    (when (and (bound-and-true-p git-gutter:diffinfos))
      (condition-case nil
          ;; We don't show added popups as that's obvious from the buffer
          (when (not (eq (git-gutter-hunk-type (git-gutter:search-here-diffinfo git-gutter:diffinfos)) 'added))
            (md/with-display-buffer-alist
             '("*\\(git-gutter:diff\\)"
               (md/display-buffer-in-overlay-margin))
             (git-gutter:popup-hunk)))
        (error
         (quit-windows-on git-gutter:popup-buffer)
         ))))

  :md/bind ((:map (md/leader-map)
                  ("g <RET>" . git-gutter-mode)
                  ("gh" . md/git-file-history)
                  ("gL" . git-gutter:popup-hunk)
                  ("gk" . md/git-gutter-previous-hunk)
                  ("gp" . md/git-gutter-previous-hunk)
                  ("gj" . md/git-gutter-next-hunk)
                  ("gn" . md/git-gutter-next-hunk)
                  ("g+" . git-gutter:stage-hunk)
                  ("g-" . git-gutter:revert-hunk))
            (:map (evil-normal-state-map)
                  ("C-j" . md/git-gutter-next-hunk)
                  ("C-k" . md/git-gutter-previous-hunk))))

(use-package github-browse-file
  :straight nil
  :load-path "vendor/github-browse-file"
  :commands (github-browse-file)
  :config
  (progn
    (setq github-browse-file-show-line-at-point t))
  :bind (:map md/leader-map
        ("go" . github-browse-file)))

(defface md/tree-root '((t :foreground "#ebdbb2" :background "#282828" :height 0.8))
  "Face for the root line of the project tree."
  :group 'tools)
(defface md/tree-directory '((t :foreground "#8ec07c" :height 0.8))
  "Face for folders in the project tree."
  :group 'tools)
(defface md/tree-file '((t :height 0.8))
  "Face for unchanged files in the project tree."
  :group 'tools)
(defface md/tree-changed '((t :foreground "#458588" :weight bold :height 0.8))
  "Face for the mark on files and folders with changes."
  :group 'tools)
(defface md/tree-added '((t :foreground "#98971a" :weight bold :height 0.8))
  "Face for the mark on files and folders that are new to git."
  :group 'tools)
(defface md/tree-ellipsis '((t :foreground "#a89984" :height 0.8))
  "Face for the ellipsis that marks a collapsed folder."
  :group 'tools)

(defface md/tree-symbol '((t :foreground "#d5c4a1" :height 0.8))
  "Face for a symbol inside a file."
  :group 'tools)
(defface md/tree-kind '((t :foreground "#928374" :height 0.8))
  "Face for the word saying what kind of symbol this is."
  :group 'tools)
(defface md/tree-guide '((t :foreground "#665c54" :height 0.8))
  "Face for the lines that join a folder to its contents."
  :group 'tools)

(defconst md/tree-buffer-name "*md-tree*")
(defvar md/tree-limit 500
  "Most entries to list for one folder, or to unfold in one go.")
(defconst md/tree-width 35 "Width of the project tree window.")
(defvar md/tree-unfolded (make-hash-table :test 'equal)
  "Table of what is unfolded.
Folders and files are keyed by absolute name, and symbols by a list of the file
name followed by the names of the symbol and those around it.")
(defvar org-imenu-depth)
(defvar org-imenu-markers)
(defvar-local md/tree-root nil)
;; All keyed by absolute name, with a trailing slash on folders, and rebuilt on
;; each refresh
(defvar-local md/tree-listing nil "Map of folder to names, from git.")
(defvar-local md/tree-marks nil "Map of file or folder to `added' or `changed'.")
(defvar-local md/tree-loaded nil "What has been read from git so far.")
(defvar md/tree-symbol-cache (make-hash-table :test 'equal)
  "Map of file to (STAMP . SYMBOLS), where STAMP changes when the file does.")

(define-derived-mode md/tree-mode special-mode "Tree"
  "Major mode for the project tree."
  (setq truncate-lines t
        left-margin-width 0)
  (setq-local global-hl-line-mode nil))

(defun md/tree-git (&rest args)
  "Run git ARGS in `default-directory'. Return NUL-separated output, or nil."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (when (eql 0 (apply #'process-file "git" nil '(t nil) nil
                              ;; Don't make a commit elsewhere fail on index.lock
                              "--no-optional-locks" args))
        (split-string (buffer-string) "\0" t)))))

(defmacro md/tree-once (key &rest body)
  "Run BODY unless it has already run for KEY since the last refresh."
  (declare (indent 1))
  `(unless (gethash ,key md/tree-loaded)
     (puthash ,key t md/tree-loaded)
     ,@body))

(defun md/tree-load-status (dir)
  "Mark the changes that git reports under DIR."
  (md/tree-once (cons 'status dir)
    (when-let* ((default-directory dir)
                (prefix (md/tree-git "rev-parse" "--show-prefix")))
      ;; rev-parse output ends with a newline, not a NUL
      (setq prefix (string-trim-right (car prefix) "\n"))
      (let ((committed (make-hash-table :test 'equal)))
        (when (md/tree-git "rev-parse" "--verify" "HEAD")
          (puthash dir t committed)
          (dolist (name (md/tree-git "ls-tree" "-r" "-d" "-z" "--name-only" "HEAD"))
            (puthash (concat dir name "/") t committed)))
        (dolist (entry (md/tree-git "status" "--porcelain" "-z" "--no-renames"
                                    "--untracked-files=all" "--" "."))
          (let ((path (concat dir (string-remove-prefix prefix (substring entry 3)))))
            (puthash path (if (memq (aref entry 0) '(?? ?A)) 'added 'changed)
                     md/tree-marks)
            (while (and (setq path (file-name-directory (directory-file-name path)))
                        (string-prefix-p dir path))
              (puthash path (if (gethash path committed) 'changed 'added)
                       md/tree-marks))))))))

(defun md/tree-load-listing (dir)
  "Read the files that git doesn't ignore under DIR."
  (md/tree-once (cons 'listing dir)
    (let ((default-directory dir)
          (seen (make-hash-table :test 'equal)))
      ;; Record that git answers for DIR, even if it has nothing to list, so
      ;; that ignored files aren't read from disk. A folder that is itself
      ;; ignored is read from disk, or it would look empty.
      (when (and (md/tree-git "rev-parse" "--is-inside-work-tree")
                 (not (md/tree-git "check-ignore" ".")))
        (puthash dir (gethash dir md/tree-listing) md/tree-listing))
      (dolist (path (md/tree-git "ls-files" "-z" "--cached" "--others" "--exclude-standard"))
        (let ((parent dir))
          (dolist (name (split-string path "/" t))
            (let ((child (concat parent name)))
              (unless (gethash child seen)
                (puthash child t seen)
                (push name (gethash parent md/tree-listing)))
              (setq parent (concat child "/")))))))))

(defun md/tree-repo-p (dir)
  "Return non-nil if DIR is the top of a git repo."
  (file-exists-p (expand-file-name ".git" dir)))

(defun md/tree-children (dir)
  "Return (NAME . DIRECTORY-P) for DIR. Folders come first."
  (when (or (equal dir md/tree-root) (md/tree-repo-p dir))
    (md/tree-load-status dir)
    (md/tree-load-listing dir))
  (let ((names (gethash dir md/tree-listing 'disk)))
    (when (eq names 'disk)
      (setq names (and (file-accessible-directory-p dir)
                       (seq-difference (directory-files dir) '("." ".." ".git")))))
    (sort (delq nil (mapcar (lambda (name)
                              (let ((path (concat dir name)))
                                ;; git still lists deleted files
                                (when (or (file-exists-p path) (file-symlink-p path))
                                  (cons name (file-directory-p path)))))
                            names))
          (lambda (a b)
            (if (eq (cdr a) (cdr b))
                (string-lessp (downcase (car a)) (downcase (car b)))
              (cdr a))))))

(defun md/tree-symbol-kind (name position group)
  "Return (KIND . NAME) for the symbol NAME at POSITION.
KIND is the word the language declares it with, such as defun or func, or nil.
GROUP is what `imenu' filed it under, if anything."
  (cond
   ((derived-mode-p 'org-mode 'markdown-mode) (cons nil name))
   ;; The Python labels already start with it
   ((string-match "\\`\\(class\\|def\\|async def\\): " name)
    (cons (match-string 1 name) (substring name (match-end 0))))
   ;; Go says type for these, which tells you less
   ((member group '("Struct" "Interface")) (cons (downcase group) name))
   (t (let ((word (save-excursion
                    (goto-char position)
                    (beginning-of-line)
                    (and (looking-at (concat "[ \t(]*"
                                             ;; Modifiers that come before the keyword
                                             "\\(?:\\(?:export\\|default\\|public\\|private\\|protected"
                                             "\\|static\\|abstract\\|final\\|pub\\|async\\)[ \t]+\\)*"
                                             ;; Only words known to declare something, as C
                                             ;; and others start with a type
                                             "\\(\\(?:cl-\\)?def[[:alnum:]*-]*\\|define-[[:alnum:]-]+\\|ert-deftest"
                                             "\\|use-package\\|func\\|function\\|fn\\|class\\|type\\|struct\\|interface"
                                             "\\|enum\\|union\\|typedef\\|const\\|var\\|let\\|trait\\|impl\\|mod"
                                             "\\|module\\|namespace\\)[ \t]"))
                         (match-string-no-properties 1)))))
        (cons (cond ((and word (not (equal word name))) word)
                    (group (downcase (string-remove-suffix "s" group))))
              name)))))

(defun md/tree-symbol (name position children group)
  "Return the entry for a symbol. Its kind is kept as a property of NAME."
  (pcase-let ((`(,kind . ,short) (md/tree-symbol-kind
                                  (substring-no-properties name) position group)))
    (cons (if kind (propertize short 'md/tree-kind kind) short)
          (cons position children))))

(defconst md/tree-kind-groups
  (concat "\\`\\(?:Functions?\\|Methods?\\|Structs?\\|Interfaces?\\|Types?\\|Alias\\|Class\\(?:es\\)?"
          "\\|Enums?\\|Unions?\\|Variables?\\|Typedefs?\\|Modules?\\|Impl\\|Fn\\|Constants?"
          "\\|Macros?\\|Packages\\|Defines\\|Traits?\\|Namespaces?\\)\\'")
  "Names that `imenu' gives to groups of one kind of symbol.")

(defun md/tree-normalise-symbols (index &optional group)
  "Turn the `imenu' INDEX into a list of (NAME POSITION . CHILDREN), in file order.
Groups that only sort symbols by kind, such as Function, are flattened.
GROUP is the one INDEX was found in."
  (let (symbols)
    (dolist (entry index)
      (let ((name (car entry)))
        (if (imenu--subalist-p entry)
            ;; A symbol with others inside names its own position in an entry
            ;; called ".", " " or "*class definition*", or in Org, on its name
            (let* ((self (seq-find (lambda (child)
                                     (string-match-p "\\`\\(?:\\.\\| \\|\\*.*definition\\*\\)\\'"
                                                     (car child)))
                                   (cdr entry)))
                   (position (if self (cdr self)
                               (get-text-property 0 'org-imenu-marker name)))
                   (children (md/tree-normalise-symbols
                              (remq self (cdr entry))
                              (and (not position)
                                   (let ((case-fold-search nil))
                                     (string-match-p md/tree-kind-groups name))
                                   name))))
              (cond
               (position
                (push (md/tree-symbol name
                                      (if (markerp position) (marker-position position) position)
                                      children nil)
                      symbols))
               ((let ((case-fold-search nil))
                  (string-match-p md/tree-kind-groups name))
                (setq symbols (append children symbols)))
               ;; Anything else holds its contents, and starts where they do
               (children
                (push (cons (substring-no-properties name)
                            (cons (cadar children) children))
                      symbols))))
          (let ((position (if (consp (cdr entry)) (cadr entry) (cdr entry))))
            (cond ((markerp position) (setq position (marker-position position)))
                  ((overlayp position) (setq position (overlay-start position))))
            ;; Negative positions are menu commands, such as rescan
            (when (and (integerp position) (> position 0))
              (push (md/tree-symbol name position nil group) symbols))))))
    ;; Org also lists a heading that has others under it as one without
    (let ((parents (mapcar #'cadr (seq-filter #'cddr symbols))))
      (setq symbols (seq-remove (lambda (symbol)
                                  (and (not (cddr symbol)) (memq (cadr symbol) parents)))
                                symbols)))
    (sort symbols (lambda (a b) (< (cadr a) (cadr b))))))

(declare-function org-imenu-get-tree "org")

(defun md/tree-number-symbols (symbols)
  "Tell apart SYMBOLS that share a name, as they are looked up by it.
The name gains a number, and keeps what to show as a property."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (symbol symbols symbols)
      (let* ((name (car symbol))
             (count (puthash name (1+ (gethash name seen 0)) seen)))
        (when (> count 1)
          (setcar symbol (propertize (format "%s\0%d" name count)
                                     'md/tree-kind (get-text-property 0 'md/tree-kind name)
                                     'md/tree-label (substring-no-properties name))))
        (md/tree-number-symbols (cddr symbol))))))

(defun md/tree-imenu ()
  "Return the symbols of the current buffer."
  (require 'imenu)
  (let ((org-imenu-depth 9)
        ;; Org clears the markers it made last time, which other users of
        ;; imenu, such as consult, may still be holding
        (org-imenu-markers nil)
        (imenu-auto-rescan t))
    (save-excursion
      (save-restriction
        (widen)
        (prog1 (md/tree-number-symbols
                (md/tree-normalise-symbols
                 ;; Org only sets this up in some sessions, so ask it directly
                 (funcall (if (derived-mode-p 'org-mode)
                              #'org-imenu-get-tree
                            imenu-create-index-function))))
          (dolist (marker org-imenu-markers)
            (set-marker marker nil)))))))

(defun md/tree-binary-p (file)
  "Return non-nil if FILE looks binary, going by a NUL byte near its start."
  (and (file-regular-p file)
       ;; Emacs decrypts these
       (not (string-match-p "\\.gpg\\'" file))
       ;; and decompresses these
       (not (jka-compr-get-compression-info file))
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 8000)
         ;; UTF-16 text is full of NULs, but says what it is
         (and (not (looking-at-p "\376\377\\|\377\376"))
              (search-forward "\0" nil t)))))

(defun md/tree-read-symbols (file)
  "Return the symbols in FILE, without leaving it open."
  (condition-case err
      (if-let* ((buffer (find-buffer-visiting file)))
          (with-current-buffer buffer (md/tree-imenu))
        (when (and (< (or (file-attribute-size (file-attributes (file-truename file))) 0) 2000000)
                   (not (md/tree-binary-p file)))
          (with-temp-buffer
            (insert-file-contents file)
            (setq default-directory (file-name-directory file)
                  buffer-file-name file)
            (unwind-protect
                ;; Delay the hooks, so that Eglot and the like don't start
                (let ((enable-local-variables nil))
                  (delay-mode-hooks (set-auto-mode))
                  (md/tree-imenu))
              (set-buffer-modified-p nil)
              (setq buffer-file-name nil)))))
    ;; Some files have nothing imenu can list, which isn't worth an error
    (imenu-unavailable nil)
    (error (message "Can't read symbols: %s" (error-message-string err))
           nil)))

(defun md/tree-file-symbols (file)
  "Return the symbols in FILE, reading them again only if it has changed."
  (let* ((stamp (if-let* ((buffer (find-buffer-visiting file)))
                    (list buffer (buffer-chars-modified-tick buffer))
                  (let ((attributes (file-attributes (file-truename file))))
                    (list (file-attribute-modification-time attributes)
                          (file-attribute-size attributes)))))
         (cached (gethash file md/tree-symbol-cache)))
    (unless (equal stamp (car cached))
      (setq cached (cons stamp (md/tree-read-symbols file)))
      (puthash file cached md/tree-symbol-cache))
    (cdr cached)))

(defun md/tree-symbols-in (key)
  "Return the symbols inside KEY, which is a file or a symbol."
  (let* ((key (ensure-list key))
         (symbols (md/tree-file-symbols (car key))))
    (dolist (name (cdr key) symbols)
      (setq symbols (cddr (assoc name symbols))))))

(defun md/tree-insert-symbols (key guides)
  "Insert the symbols inside KEY, with GUIDES as the lines for the levels above."
  (let* ((symbols (md/tree-symbols-in key))
         (more (max 0 (- (length symbols) md/tree-limit))))
    (cl-loop
     for ((name position . children) . rest) on (seq-take symbols md/tree-limit)
     for last = (not (or rest (> more 0)))
     for child = (append (ensure-list key) (list name))
     for open = (and children (gethash child md/tree-unfolded))
     do
     (insert (propertize (concat guides (if last "└ " "├ ")) 'face 'md/tree-guide)
             (if-let* ((kind (get-text-property 0 'md/tree-kind name)))
                 (propertize (concat kind " ") 'face 'md/tree-kind)
               "")
             ;; Not `propertize', which would keep the kind on the name
             (propertize (substring-no-properties
                          (or (get-text-property 0 'md/tree-label name) name))
                         'face 'md/tree-symbol 'mouse-face 'highlight)
             (if (and children (not open))
                 (propertize " …" 'face 'md/tree-ellipsis)
               "")
             (propertize "\n" 'face 'md/tree-guide))
     (add-text-properties (line-beginning-position 0) (point)
                          (list 'md/tree-path child 'md/tree-position position))
     (when open
       (md/tree-insert-symbols child (concat guides (if last "  " "│ ")))))
    (when (> more 0)
      (insert (propertize (concat guides "└ ") 'face 'md/tree-guide)
              (propertize (format "… and %d more\n" more) 'face 'md/tree-ellipsis)))))

(defun md/tree-insert (dir &optional guides)
  "Insert the contents of DIR.
GUIDES is the lines to draw for the folders above, or nil at the top level."
  (let* ((children (md/tree-children dir))
         (more (max 0 (- (length children) md/tree-limit))))
    (cl-loop
     for ((name . directory-p) . rest) on (seq-take children md/tree-limit)
     for last = (not (or rest (> more 0)))
     for path = (concat dir name (and directory-p "/"))
     for open = (gethash path md/tree-unfolded)
     do
     ;; Read an unfolded repo's status before drawing its own line. A folded
     ;; repo isn't read at all, as that is slow with many of them.
     (when (and open (md/tree-repo-p path))
       (md/tree-load-status path))
     (insert (propertize (concat guides (and guides (if last "└ " "├ ")))
                         'face 'md/tree-guide)
             (propertize name
                         'face (if directory-p 'md/tree-directory 'md/tree-file)
                         'mouse-face 'highlight)
             (pcase (or (gethash path md/tree-marks)
                        ;; git names a submodule without a slash
                        (gethash (directory-file-name path) md/tree-marks))
               ('added (propertize " +" 'face 'md/tree-added))
               ('changed (propertize " ~" 'face 'md/tree-changed))
               (_ ""))
             (if (and directory-p (not open))
                 (propertize " …" 'face 'md/tree-ellipsis)
               "")
             ;; The newline is small too, so it doesn't make the line any taller
             (propertize "\n" 'face 'md/tree-guide))
     (put-text-property (line-beginning-position 0) (point) 'md/tree-path path)
     (when open
       ;; The top level has no lines, so its contents start them off
       (let ((below (if (equal dir md/tree-root)
                        ""
                      (concat guides (if last "  " "│ ")))))
         (if directory-p
             (md/tree-insert path below)
           (md/tree-insert-symbols path below)))))
    (when (> more 0)
      (insert (propertize (concat guides (and guides "└ ")) 'face 'md/tree-guide)
              (propertize (format "… and %d more\n" more) 'face 'md/tree-ellipsis)))))

(defun md/tree-goto (path)
  "Move point to the line for PATH. Return non-nil if it is shown."
  (goto-char (point-min))
  (when-let* ((match (and path (text-property-search-forward 'md/tree-path path #'equal))))
    (goto-char (prop-match-beginning match))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point)))
    t))

(defun md/tree-title ()
  "Return the root's name, cut from the left to fit the window."
  (let ((name (abbreviate-file-name (directory-file-name md/tree-root)))
        ;; Graphical frames fit more, as the face is smaller
        (width (1- (if (display-graphic-p) (floor md/tree-width 0.8) md/tree-width))))
    (if (> (length name) width)
        (concat "…" (substring name (- (length name) width -1)))
      name)))

(defun md/tree-render ()
  "Redraw the tree, keeping point on the same entry."
  (let* ((window (get-buffer-window nil t))
         ;; A window that isn't selected has its own point
         (path (get-text-property (if window (window-point window) (point))
                                  'md/tree-path))
         (line (line-number-at-pos (and window (window-point window))))
         (start (and window (window-start window)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (md/tree-title) 'face 'md/tree-root) "\n")
    (md/tree-insert md/tree-root)
    (unless (md/tree-goto path)
      (goto-char (point-min))
      (forward-line (1- line)))
    (when window
      (set-window-start window (min start (point-max)) t)
      (set-window-point window (point)))))

(defun md/tree-refresh ()
  "Re-read the files and redraw the tree."
  (interactive)
  (when-let* ((buffer (get-buffer md/tree-buffer-name)))
    (with-current-buffer buffer
      (unless (file-accessible-directory-p md/tree-root)
        (message "%s has gone, showing its parent" md/tree-root)
        (while (not (file-accessible-directory-p md/tree-root))
          (setq md/tree-root (file-name-directory (directory-file-name md/tree-root))))
        (setq default-directory md/tree-root))
      (setq md/tree-listing (make-hash-table :test 'equal)
            md/tree-marks (make-hash-table :test 'equal)
            md/tree-loaded (make-hash-table :test 'equal))
      (md/tree-render))))

(defun md/tree-after-save ()
  "Refresh a visible tree when a file under its root is saved."
  (when-let* ((buffer (get-buffer md/tree-buffer-name))
              ((get-buffer-window buffer t))
              ((file-in-directory-p buffer-file-name (buffer-local-value 'md/tree-root buffer))))
    (md/tree-refresh)))

(add-hook 'after-save-hook #'md/tree-after-save)

(defun md/tree-current-root ()
  "Return the current project root, or else the current directory."
  (file-name-as-directory
   (expand-file-name
    (if-let* ((project (project-current)))
        (project-root project)
      default-directory))))

(defun md/tree-set-root (root)
  "Show ROOT in the current tree buffer."
  (setq md/tree-root root
        default-directory root)
  (md/tree-refresh))

(defun md/tree-show (root)
  "Show the tree for ROOT in a side window and select it."
  (let ((buffer (get-buffer-create md/tree-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'md/tree-mode)
        (md/tree-mode))
      (md/tree-set-root root))
    (select-window
     (display-buffer-in-side-window
      buffer `((side . left)
               (window-width . ,md/tree-width)
               (window-parameters (no-delete-other-windows . t)))))))

(defun md/tree-visited-file ()
  "Return the file that the current buffer is showing, or nil."
  (buffer-file-name (or (buffer-base-buffer) (current-buffer))))

(defun md/tree-show-file (root file)
  "Show the tree for ROOT, with point on FILE if it is given and under ROOT."
  (let ((path (and file (file-relative-name file root))))
    (when (and path (string-prefix-p "../" path))
      (setq path (file-relative-name (file-truename file) (file-truename root))))
    (md/tree-show root)
    (goto-char (point-min))
    (when (and path (not (string-prefix-p "../" path)))
      (let ((dir root))
        (dolist (name (butlast (split-string path "/")))
          (setq dir (concat dir name "/"))
          (puthash dir t md/tree-unfolded)))
      (md/tree-render)
      (unless (md/tree-goto (concat root path))
        (message "%s is not shown in the tree" path)))))

(defun md/tree ()
  "Show the tree for the current project, on the current file.
Close it instead if it is selected, or already shows that project."
  (interactive)
  (if (derived-mode-p 'md/tree-mode)
      (delete-window)
    (let* ((root (md/tree-current-root))
           (buffer (get-buffer md/tree-buffer-name))
           (window (and buffer (get-buffer-window buffer))))
      (if (and window (equal root (buffer-local-value 'md/tree-root buffer)))
          (delete-window window)
        ;; Start folded, apart from the way to the current file
        (clrhash md/tree-unfolded)
        (md/tree-show-file root (md/tree-visited-file))))))

(defun md/tree-root-down ()
  "Make the folder at point the root."
  (interactive)
  (let ((path (get-text-property (point) 'md/tree-path)))
    (if (not (and (stringp path) (directory-name-p path)))
        (message "Not a folder")
      (md/tree-set-root path)
      (goto-char (point-min)))))

(defun md/tree-root-up ()
  "Make the parent of the root the new root."
  (interactive)
  (let ((old md/tree-root)
        (parent (file-name-directory (directory-file-name md/tree-root))))
    (unless (equal old parent)
      (puthash old t md/tree-unfolded)
      (md/tree-set-root parent)
      (md/tree-goto old))))

(defun md/tree-reveal ()
  "Show the tree with the current file revealed, never closing it."
  (interactive)
  (let ((file (or (md/tree-visited-file)
                  (user-error "No file is being visited"))))
    (unless (get-buffer-window md/tree-buffer-name)
      (clrhash md/tree-unfolded))
    (md/tree-show-file (md/tree-current-root) file)))

(defun md/tree-main-window ()
  "Return the most recently used window that isn't a side window, or nil."
  (car (sort (seq-remove (lambda (w) (window-parameter w 'window-side))
                         (window-list nil 'never))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun md/tree-symbol-position (names)
  "Return where the symbol found by NAMES now is in the current buffer, or nil."
  (when-let* ((symbols (ignore-errors (md/tree-imenu))))
    (let (symbol)
      (while (and names (setq symbol (assoc (pop names) symbols)))
        (setq symbols (cddr symbol)))
      (cadr symbol))))

(defun md/tree-open ()
  "Expand or collapse the folder at point, or open the file or symbol at point."
  (interactive)
  (when-let* ((path (get-text-property (point) 'md/tree-path)))
    (if (and (stringp path) (directory-name-p path))
        (progn
          (if (gethash path md/tree-unfolded)
              (remhash path md/tree-unfolded)
            (puthash path t md/tree-unfolded))
          (md/tree-render))
      (let ((file (car (ensure-list path)))
            (position (get-text-property (point) 'md/tree-position))
            (window (md/tree-main-window)))
        (when (or (find-buffer-visiting file)
                  (not (md/tree-binary-p file))
                  (y-or-n-p (format "%s looks binary. Open it? "
                                    (file-name-nondirectory file))))
          (if (not window)
              (find-file-other-window file)
            (select-window window)
            (find-file file))
          (when position
            ;; The file may have changed since the tree read it
            (setq position (or (and (consp path)
                                    (md/tree-symbol-position (cdr path)))
                               position))
            (unless (<= (point-min) position (point-max))
              (widen))
            (goto-char position)
            (when (derived-mode-p 'org-mode 'outline-mode)
              (org-fold-show-context))
            (dolist (overlay (overlays-at (point)))
              (when (overlay-get overlay 'invisible)
                (if-let* ((show (overlay-get overlay 'isearch-open-invisible)))
                    (funcall show overlay)
                  (delete-overlay overlay))))
            ;; Near the top, to show as much of it as possible
            (recenter 3)))))))

(defun md/tree-peek ()
  "Open the file or symbol at point, but stay in the tree."
  (interactive)
  (let ((tree (selected-window)))
    (md/tree-open)
    (select-window tree)))

(defun md/tree-subfolders (dir)
  "Return the folders listed directly in DIR."
  (cl-loop for (name . directory-p) in (seq-take (md/tree-children dir) md/tree-limit)
           when directory-p collect (concat dir name "/")))

(defun md/tree-fold-under (dir)
  "Fold every folder below DIR."
  (dolist (path (hash-table-keys md/tree-unfolded))
    (when (and (string-prefix-p dir (car (ensure-list path))) (not (equal dir path)))
      (remhash path md/tree-unfolded))))

(defun md/tree-unfold-all (dir)
  "Unfold the folders below DIR, a level at a time, up to `md/tree-limit' entries.
Return non-nil if any more were unfolded."
  (let ((count (length (md/tree-children dir)))
        (queue (md/tree-subfolders dir))
        changed skipped)
    (while queue
      (let ((path (pop queue))
            size)
        (cond
         ;; Following links could show things twice, or never end
         ((file-symlink-p (directory-file-name path)))
         ;; Reading a repo is slow, so read no more once something hasn't fitted
         ((and skipped (md/tree-repo-p path)))
         ((> (+ count (setq size (length (md/tree-children path)))) md/tree-limit)
          (setq skipped t))
         (t (unless (gethash path md/tree-unfolded)
              (puthash path t md/tree-unfolded)
              (setq changed t))
            (setq count (+ count size)
                  queue (append queue (md/tree-subfolders path)))))))
    (when skipped
      (message "Left some folders folded, to stay under %d entries" md/tree-limit))
    changed))

(defun md/tree-cycle-under (dir)
  "Step DIR from showing its contents, to everything, to folded folders.
Return nil once there is nothing further to unfold."
  (and (seq-every-p (lambda (path) (not (gethash path md/tree-unfolded)))
                    (md/tree-subfolders dir))
       (md/tree-unfold-all dir)))

(defun md/tree-symbol-parents (key)
  "Return the keys of the symbols directly in KEY that have others inside."
  (cl-loop for (name _ . children) in (seq-take (md/tree-symbols-in key) md/tree-limit)
           when children collect (append (ensure-list key) (list name))))

(defun md/tree-fold-symbols (key)
  "Fold KEY, a file or symbol, and everything inside it."
  (let ((prefix (ensure-list key)))
    (dolist (other (hash-table-keys md/tree-unfolded))
      (when (and (consp other) (equal prefix (seq-take other (length prefix))))
        (remhash other md/tree-unfolded))))
  (remhash key md/tree-unfolded))

(defun md/tree-unfold-symbols (key)
  "Unfold the symbols below KEY, a level at a time, up to `md/tree-limit' entries.
Return non-nil if any more were unfolded."
  (let ((count (length (md/tree-symbols-in key)))
        (queue (md/tree-symbol-parents key))
        changed)
    (while queue
      (let* ((child (pop queue))
             (size (length (md/tree-symbols-in child))))
        (when (<= (+ count size) md/tree-limit)
          (unless (gethash child md/tree-unfolded)
            (puthash child t md/tree-unfolded)
            (setq changed t))
          (setq count (+ count size)
                queue (append queue (md/tree-symbol-parents child))))))
    changed))

(defun md/tree-cycle-symbols (key)
  "Step the file or symbol KEY from folded, to its contents, to everything."
  (cond ((not (gethash key md/tree-unfolded))
         (puthash key t md/tree-unfolded))
        ((not (and (seq-every-p (lambda (child) (not (gethash child md/tree-unfolded)))
                                (md/tree-symbol-parents key))
                   (md/tree-unfold-symbols key)))
         (md/tree-fold-symbols key))))

(defun md/tree-tab ()
  "Cycle the folder, file or symbol at point.
It goes from folded, to its contents, to everything under it. A file or symbol
with nothing inside is opened instead, leaving point in the tree."
  (interactive)
  (when-let* ((path (get-text-property (point) 'md/tree-path)))
    (cond
     ((not (and (stringp path) (directory-name-p path)))
      (if (not (md/tree-symbols-in path))
          (md/tree-peek)
        (md/tree-cycle-symbols path)
        (md/tree-render)))
     (t
      (cond ((not (gethash path md/tree-unfolded))
             (md/tree-fold-under path)
             (puthash path t md/tree-unfolded))
            ((not (md/tree-cycle-under path))
             (md/tree-fold-under path)
             (remhash path md/tree-unfolded)))
      (md/tree-render)))))

(defun md/tree-shift-tab ()
  "Cycle the whole tree: all folded, one level unfolded, then everything."
  (interactive)
  (let ((folders (md/tree-subfolders md/tree-root)))
    (cond ((seq-every-p (lambda (path) (not (gethash path md/tree-unfolded))) folders)
           (md/tree-fold-under md/tree-root)
           (dolist (path folders)
             (puthash path t md/tree-unfolded)))
          ;; Unfold everything if only the first level is open
          ((not (and (seq-every-p (lambda (path)
                                    ;; Don't read folded folders just to check them
                                    (or (not (gethash path md/tree-unfolded))
                                        (seq-every-p (lambda (sub) (not (gethash sub md/tree-unfolded)))
                                                     (md/tree-subfolders path))))
                                  folders)
                     (md/tree-unfold-all md/tree-root)))
           (md/tree-fold-under md/tree-root)))
    (md/tree-render)))

(defun md/tree-next-folder (&optional backward)
  "Move to the next folder line, or the previous one if BACKWARD."
  (interactive)
  (let ((start (point))
        (step (if backward -1 1))
        found)
    (while (and (not found) (zerop (forward-line step)) (not (eobp)))
      (let ((path (get-text-property (point) 'md/tree-path)))
        (setq found (and (stringp path) (directory-name-p path)))))
    (unless found
      (goto-char start))))

(defun md/tree-previous-folder ()
  "Move to the previous folder line."
  (interactive)
  (md/tree-next-folder t))

(defun md/tree-click (event)
  "Open the entry clicked on in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (md/tree-open))

;; The terminal theme was applied before these faces existed
(md/terminal-theme-overrides)

(use-package emacs
  :init
  (evil-set-initial-state 'md/tree-mode 'normal)
  :md/bind ((:map (md/leader-map)
                  ("T" . md/tree)
                  ("jT" . md/tree-reveal))
            (:map (md/tree-mode-map . normal)
                  ("RET" . md/tree-open)
                  ("L" . md/tree-root-down)
                  ("H" . md/tree-root-up)
                  ("TAB" . md/tree-tab)
                  ("<tab>" . md/tree-tab)
                  ("<backtab>" . md/tree-shift-tab)
                  ("S-<tab>" . md/tree-shift-tab)
                  ("<mouse-1>" . md/tree-click)
                  ("R" . md/tree-refresh)
                  ("gj" . md/tree-next-folder)
                  ("gk" . md/tree-previous-folder)
                  ("q" . quit-window))))

(use-package magit
  :defer t
  :init

  (defun md/send-emacs-ret ()
    "Send RET in emacs state, and then put the buffer back in normal state.
This is useful because RET is bound to different functions at different points
in magit buffers and I'm not sure an easy way to replicate that in my normal
mode bindings"
    (interactive)
    (let ((orig-buf (current-buffer)))
      (evil-emacs-state)
      (execute-kbd-macro (kbd "RET"))
      (with-current-buffer orig-buf
        (evil-normal-state))))

  :config
  (evil-set-initial-state 'magit-status-mode 'normal)
  (evil-set-initial-state 'magit-blame-mode 'normal)
  (evil-set-initial-state 'magit-log-mode 'normal)
  (evil-set-initial-state 'magit-diff-mode 'normal)
  (evil-set-initial-state 'magit-revision-mode 'normal)
  :md/bind (
            (:map (md/leader-map)
                  ("gg" . magit-status)
                  ("gb" . magit-blame)
                  ("gl" . magit-log-current)
                  ("gC" . magit-commit)
                  ("gP" . magit-push))
            (:map (magit-blame-mode-map . normal)
                  ("RET" . magit-show-commit)
                  ("q" . magit-blame-quit)
                  ("gj" . magit-blame-next-chunk)
                  ("gk" . magit-blame-previous-chunk))
            (:map (magit-status-mode-map . normal)
                  ("j" . evil-next-line)
                  ("k" . evil-previous-line)
                  ("gj" . magit-section-forward)
                  ("gk" . magit-section-backward)
                  ("<RET>" . md/send-emacs-ret)
                  ("C" . magit-commit)
                  ("R" . magit-refresh)
                  ("+" . magit-stage)
                  ("-" . magit-unstage))
            (:map (magit-section-mode-map . normal)
                  ("j" . evil-next-line)
                  ("k" . evil-previous-line)
                  ("gj" . magit-section-forward)
                  ("gk" . magit-section-backward))
            (:map (magit-log-mode-map . normal)
                  ("<RET>" . md/send-emacs-ret))))

(use-package eglot
  :straight nil ;; Use the builtin version, don't download
  :defer t
  ;; These don't come with their own autoloads
  :commands (eglot-shutdown md/eglot-rename-and-save md/eglot-helpful)
  :config
  ;; eldoc and flymake make too much noise -- disable by default.
  ;;
  ;; For imenu, the languages I'm initially using with eglot are using have imenu
  ;; functions provided by treesit, which use labels like *class definition* and
  ;; *function definition* to show the imenu results as a tree in the same order
  ;; defined in the file. Eglot seems to instead break it into symbol types,
  ;; which is much less useful. So we stick with the treesit implementation for now,
  ;; and just use eglot for project-wide search etc.
  ;;
  ;; For some reason this doesn't get picked up setting via :custom, so we do it
  ;; with setq.
  (setq eglot-stay-out-of '(flymake imenu))

  ;; Changes supposed to help with performance
  (fset #'jsonrpc--log-event #'ignore)
  (setq eglot-events-buffer-config '(:size 0 :format full))

  ;; [2024-10-27] Eglot hard-codes calling this function on eldoc symbol hover,
  ;; to highlight the current symbol with eglot-highlight-symbol-face. I don't
  ;; want this but there's no builtin way to disable it, so just redefine the
  ;; function.
  (defun eglot--highlight-piggyback (_cb))

  ;; TODO: these functions are very rough atm, needs some work
  (define-derived-mode md/eglot-helpful-mode special-mode "Eglot-Helpful"
    "Major mode for displaying Eglot information about a symbol.
Similar to help/helpful, but for eglot rather than emacs lisp."
    (read-only-mode 1))

  (defun md/eglot-helpful ()
    "Display information about the symbol at point, and switch to it.
The information is shown in a buffer named \"*eglot-help*\"."
    (interactive)
    (if-let* ((server (eglot-current-server))
             (symbol-name (thing-at-point 'symbol t))
             (original-buffer (current-buffer)))  ;; Store the original buffer
        (with-current-buffer (get-buffer-create "*eglot-help*")
          ;; Temporarily disable read-only mode
          (read-only-mode -1)
          (erase-buffer)
          (insert (format "Symbol: %s\n\n" symbol-name))
          ;; Switch to the original buffer to retrieve hover info
          (insert (or (with-current-buffer original-buffer
                        (md/eglot-get-hover-info)) ""))

          (insert "\n\nFull definition:\n\n")
          (insert (or (with-current-buffer original-buffer
                        (md/eglot-get-full-definition)) ""))
          ;; Re-enable read-only mode and switch to our custom mode
          (md/eglot-helpful-mode)
          ;; Display and switch to the buffer
          (pop-to-buffer (current-buffer))
          (goto-char (point-min)))
      (message (if (eglot-current-server)
                   "No symbol at point."
                 "No active Eglot server for the current buffer."))))

  (defun md/eglot-get-hover-info ()
    "Return Eglot hover information for the symbol at point.
The result is a propertized string."
    (when-let* ((server (eglot-current-server)))
      (let* ((hover-info (jsonrpc-request server :textDocument/hover
                                          (eglot--TextDocumentPositionParams)))
             (contents (plist-get hover-info :contents))
             (range (plist-get hover-info :range)))
        (if (and contents (not (seq-empty-p contents)))
            (eglot--hover-info contents range)  ;; Use eglot's internal hover formatting
          "No hover information available."))))

  (defun md/eglot-get-full-definition ()
    "Get the full definition of the symbol at point.
Uses `textDocument/definition` and `textDocument/documentSymbol`."
    (when-let* ((server (eglot-current-server))
                (symbol-name (thing-at-point 'symbol t))
                ;; Step 1: Get the definition location of the symbol at point
                (definition-info (jsonrpc-request server :textDocument/definition
                                                  (eglot--TextDocumentPositionParams))))
      ;; Extract the URI and position from the definition-info
      (pcase definition-info
        (`[(:uri ,uri :range (:start ,_start :end ,_end))]
         ;; Step 2: Get document symbols in the target file (URI)
         (md/find-symbol-in-external-file symbol-name uri))
        (_ (message "No definition found for symbol: %s" symbol-name)))))

  (defun md/find-symbol-in-external-file (symbol-name uri)
    "Return the full definition of SYMBOL-NAME in the file at URI."
    (let* ((server (eglot-current-server))
          (document-symbols (jsonrpc-request server :textDocument/documentSymbol
                                             `(:textDocument (:uri ,uri)))))
      ;; Convert the URI to a file path and find the full definition range in the document symbols
      (md/find-symbol-in-symbols symbol-name document-symbols (eglot-uri-to-path uri))))

  (defun md/find-symbol-in-symbols (symbol-name symbols filename)
    "Search SYMBOLS from FILENAME recursively for SYMBOL-NAME."
    (setq symbols (if (vectorp symbols) (append symbols nil) symbols))  ;; Ensure symbols is a list
    (catch 'found
      (dolist (symbol symbols)
        (let ((name (plist-get symbol :name))
              (range (plist-get symbol :range)))
          (cond ((and name (string= name symbol-name))
                 (throw 'found (md/eglot--fetch-code-snippet filename
                                                             (plist-get range :start)
                                                             (plist-get range :end))))
                ((plist-get symbol :children)
                 (let ((result (md/find-symbol-in-symbols symbol-name (plist-get symbol :children) filename)))
                   (when result
                     (throw 'found result)))))))))

  (defun md/eglot--fetch-code-snippet (filename start end)
    "Fetch code snippet from FILENAME between START and END positions."
    (when (and filename (file-readable-p filename))
      (with-temp-buffer
        (insert-file-contents filename)
        (goto-char (point-min))
        ;; Convert LSP positions to buffer positions
        (let ((beg (eglot--lsp-position-to-point start))
              (fin (eglot--lsp-position-to-point end))
              (mode (assoc-default filename auto-mode-alist #'string-match)))
          (when mode
            (funcall mode)
            (font-lock-ensure))
          (buffer-substring beg fin)))))

  (defun md/eglot-rename-and-save ()
    "Eglot doesn't handle saving edited buffers, which is annoying as we
generally want to save after a rename so that build/test steps will pick up the
new code."
    (interactive)
    (call-interactively 'eglot-rename)
    (save-some-buffers))

  :custom
  (eglot-report-progress nil "Eglot spams the minibuffer a lot on save -- this seems to keep it quieter")

  :md/bind ((:map (md/leader-map)
                  ("ll" . eglot)
                  ("lR" . md/eglot-rename-and-save)
                  ("lL" . eglot-shutdown))
            (:map (md/eglot-helpful-mode-map  . normal)
                  ("q" . md/quit-and-kill-window))))

(use-package consult-eglot
  :defer t
  :commands (consult-eglot-symbols)
  :init

  (defun md/consult-eglot-xref-dwim ()
    "If eglot is enabled and managing xref, consult-eglot-symbols is
similar to xref-find-apropos, because they both call :workspace/symbol on the
language server. The main difference is that consult-eglot-symbols groups and
lets you filter by symbol type, which can be useful if there are lots of
matches. Xref-find-apropos groups by file and doesn't show the type of the
symbol. I don't want to have to think about using both functions, so if
consult-eglot-symbols works, we'll use that, otherwise we fall back to
xref-find-apropos.

This should catch cases both where eglot isn't running for a buffer, and also
where the language server doesn't support the workspace/symbol call, in which
case if another xref backend is available that will be used instead.

If the eglot xref backend gets updated to provide more symbol-type-aware
features, then I can get rid of this and just use xref."
    (interactive)
     (condition-case nil
         (call-interactively #'consult-eglot-symbols)
       (error
        (call-interactively #'xref-find-apropos))))

  :md/bind ((:map (md/leader-map)
              ("j ." . md/consult-eglot-xref-dwim))))

(use-package eldoc
  :straight nil
  :demand t

  :custom
    (eldoc-documentation-strategy 'eldoc-documentation-compose "Allow eldoc to pull in info from multiple sources")
    (eldoc-echo-area-use-multiline-p nil "Don't keep increasing the minibuffer size to show big docs"))

(use-package treesit
  :straight nil
  :demand t

  :config
  (defun md/treesit-install-all-languages ()
    "From https://www.masteringemacs.org/article/how-to-get-started-tree-sitter"
    (interactive)
    (mapc #'treesit-install-language-grammar (mapcar #'car treesit-language-source-alist)))

  ;; A plain defvar, so `:custom' doesn't apply it
  (add-to-list 'treesit-language-source-alist
               '(python "https://github.com/tree-sitter/tree-sitter-python"))

  :custom
  ;; Offers to install these grammars if they're missing. Keep this above
  ;; `major-mode-remap-alist', which setting it also changes
  (treesit-enabled-modes
   '(dockerfile-ts-mode go-ts-mode go-mod-ts-mode go-work-ts-mode))

  (major-mode-remap-alist
   '((python-mode . python-ts-mode))
   "Introduced in Emacs 29, presumably to support treesitter")

  (treesit-font-lock-level 4))

(use-package treesit-fold
  :straight (treesit-fold :type git :host github :repo "emacs-tree-sitter/treesit-fold")
  :demand t
  :config

  (defun md/treesit-fold-global-toggle ()
    "Treesit doesn't provide a global toggle function"
    (interactive)
    ;; There's no builtin function that encapsulates the "is anything folded"
    ;; concept, but it looks like we can pull these overlays within a region
    ;; to achieve it
    (if (treesit-fold--overlays-in 'invisible 'treesit-fold (point-min) (point-max))
        (treesit-fold-open-all)
      (treesit-fold-close-all)))

  :hook (prog-mode . treesit-fold-mode)
  :md/bind ((:map (prog-mode-map . normal)
                  ("<tab>" . treesit-fold-toggle)
                  ("<backtab>" . md/treesit-fold-global-toggle))))

(use-package rainbow-mode
  :hook
  (css-mode help-mode html-mode web-mode)
  :bind (:map md/leader-map
              ("tr" . rainbow-mode)))

(use-package terraform-mode
  :defer t)

(use-package python
  :demand t

  :init
  (defun md/find-python-executable ()
    "Find the current project's python executable.
If a venv directory exists in the project root, this takes preference.
Otherwise, we try to look at pyrightconfig.json, as this is where I'm
telling pyright which python to use.

This can be used to run scripts in the context of the project's python
-- this is initially just used by `md/find-python-packages', but has
other uses."

    (let* ((project-root (project-root (project-current)))
           ;; If there's a venv directory, prefer it
           (default-python-path (expand-file-name "venv/bin/python" project-root)))
      (if (and default-python-path (file-executable-p default-python-path))
          default-python-path
        ;; If no venv directory, assume I'm configuring `pyrightconfig.json` and we can grab it there
        (let* ((pyright-config (expand-file-name "pyrightconfig.json" project-root))
               (python-path
                (when (file-exists-p pyright-config)
                  (let* ((config (json-read-file pyright-config))
                         (venv-path (cdr (assoc 'venvPath config)))
                         (venv-name (cdr (assoc 'venv config))))
                    (when (and venv-path venv-name)
                      (expand-file-name "bin/python" (expand-file-name venv-name venv-path)))))))
          ;; Return the found path or fallback to "python" if not found
          (if (and python-path (file-executable-p python-path))
              python-path
            "python")))))

  (defun md/find-python-packages ()
    "Return a list of paths to all importable python packages.
These are found by running a python script. Idea is that this can be
used to run consult-ripgrep or consult-fd, or eglot commands. It seems
to be a lot more reliable and faster than attempting to get the same
info out of eglot or an lsp server directly."
    (let* ((script-path (md/dotfiles-get-path "emacs.2023.symlink/find_packages.py"))
           (output (shell-command-to-string (concat (md/find-python-executable) " " (shell-quote-argument script-path)))))
      (if (string-empty-p output)
          (message "No packages found or script returned empty output.")
        (split-string output "\n" t))))

  :config
  (defun md/python-imenu-format-item-label (type name)
    "Instead of the default format of eg. `my_function (def)`, use `def:
myfunction`. This makes it easier to read."
    (format "%s: %s" type name))

  ;; These are plain defvars, so `:custom' doesn't apply them
  (setq python-imenu-format-item-label-function #'md/python-imenu-format-item-label
        python-imenu-format-parent-item-label-function #'md/python-imenu-format-item-label))

(use-package php-mode
  :defer t)

(use-package yaml-mode
  :defer t)

(use-package web-mode
  :mode ("\\.html\\'" "\\.djhtml\\'")
  :custom
  (web-mode-enable-engine-detection t))

(use-package diff-mode
  :md/bind ((:map (diff-mode-map . normal)
                  ("q" . quit-window))))

(use-package conf-mode
  :mode (("\\.conf\\'" . conf-mode)
         ("\\.cfg\\'" . conf-mode)
         ("\\(?:/\\.[^/]*\\|/[^/.]+\\)rc\\'" . conf-mode)
         ("\\.ssh/config\\'" . conf-mode)
         ("\\.ini\\'" . conf-mode)))

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.gfm\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :md/bind ((:map (markdown-mode-map . normal)
                  ;; Markdown-cycle behaves like org-cycle, but by default is only
                  ;; enabled in insert mode. gfm-mode-map inherits from
                  ;; markdown-mode-map, so this will enable it in both.
                  ("TAB" . markdown-cycle)
                  ("gk" . markdown-previous-visible-heading)
                  ("gj" . markdown-next-visible-heading))))

(use-package gptel
  :disabled t
  :defer t
  :hook (org-mode . md/org-mode-gptel-hook)
  :init

  (defun md/gptel-same-window ()
    "In theory gptel-display-buffer-action should work, but I found
trying to display in the same window leads to it displaying in the minibuffer,
so we wrap gptel and explicitly switch to the buffer."
    (interactive)
    (let ((this-gptel-buffer nil))
      (save-window-excursion
        (setq this-gptel-buffer (call-interactively 'gptel)))
      (switch-to-buffer this-gptel-buffer)))

  (defun md/org-mode-gptel-hook ()
    "If an org buffer ends in .gptel.org, start gptel-mode."
    (when (and (buffer-file-name)
               (string-suffix-p ".gptel.org" (buffer-file-name)))
      (gptel-mode)))

  (require 'comint) ;; for the face below
  (font-lock-add-keywords 'org-mode '(("^-\\{5,\\}" (0 'comint-highlight-prompt))))

  (defun md/gptel-goto-next ()
    "Move to the next line that matches the horizontal rule we're using as a chat
  divider."
    (interactive)
    (let ((current-pos (point))
          (regex "^-\\{5,\\}"))
      (forward-char 1)  ;; If we're already on one we don't want to match the same one
      (if (re-search-forward regex nil t)
          (goto-char (match-beginning 0))
        (goto-char current-pos) (message "No match"))))

  (defun md/gptel-goto-previous ()
    "Move to the previous line that matches the horizontal rule we're using as a
chat divider"
    (interactive)
    (let ((current-pos (point))
          (regex "^-\\{5,\\}"))
      (if (re-search-backward regex nil t)
          (goto-char (match-beginning 0))
        (goto-char current-pos) (message "No match"))))

  (defun md/gptel-post-response (start end)
    "Try to fill columns for the text items in the response.
This makes it easier to read and more consistent with the rest of the buffer.

We do this in a temp buffer and then replace the original contents:
this way it's possible to get the size of the new region, and add the
appropriate text properties so that gptel knows it's a response."
    (when (eq major-mode 'org-mode)
      (let* ((original-text (buffer-substring-no-properties start end))
             (original-size (length original-text))
             ;; gptel seems to have two states for its text properties: text is either
             ;; it's part of the response, or its part of the request prompt.
             ;; This means the prompt and response prefixes get grouped into one of those.
             ;; gptel includes code that tries to strip the prefixes in a couple of places,
             ;; but it doesn't work reliably. The result is that the prompt prefix can get
             ;; sent to the LLM, and the LLM sometimes then imitates it in the
             ;; response and you end up with duplicates.
             ;;
             ;; To get around this, I'm stripping all occurrences of the prefix
             ;; from the response text, and then we re-insert them if needed
             ;; below.
             (original-text-no-prefixes
              (s-trim
              (replace-regexp-in-string
               (regexp-quote (s-trim (gptel-prompt-prefix-string)))
               ""
               (replace-regexp-in-string
                (regexp-quote (s-trim (gptel-response-prefix-string)))
                              "" original-text))))
             (in-gptel-mode gptel-mode)
             (new-size)
             (size-difference)
             (new-end)
             (el)
             (new-text))

        (with-temp-buffer
          (org-mode) ;; must be done before the prefix insert
          (when (not in-gptel-mode)
            ;; gptel-mode has the useful feature of inserting prompt/response prefix strings.
            ;; These are not used if invoked directly as (gptel-send) outside the context of the buffer,
            ;; but I would like to do that. So, if we're not in gptel-mode
            ;; already, insert the response prefix string.
            (insert (gptel-response-prefix-string)))
          (insert original-text-no-prefixes)
          (goto-char (point-min))
          (while (not (eobp))
            (setq el (org-element-at-point))
            (when (or (eq (org-element-type el) 'paragraph)
                      (eq (org-element-type el) 'item)
                      (eq (org-element-type el) 'plain-list))
              (org-fill-element))
            (forward-line 1))
          ;; Similar to the the response prefix -- see above.
          ;;
          ;; NOTE: I originally wrapped this in (when (not in-gptel-mode)), but
          ;; my custom prefix stripping implementation above means that we also
          ;; need to insert this in gptel mode.
          (insert "\n\n" (gptel-prompt-prefix-string))
          (setq new-size (buffer-size))
          (setq size-difference (- new-size original-size)) ;; New size expected to be bigger
          (setq new-text (buffer-string))
          (setq new-end (+ end size-difference)))

        ;;(message "start:%s end:%s new-size:%s size-difference:%s new-end:%s original-text:%s new-text:%s"
        ;;         start end new-size size-difference new-end original-text new-text)

        ;; Replace the text
        (goto-char start)
        (delete-region start end)
        (insert new-text)

        ;; gptel uses text properties to figure out which parts of the buffer were
        ;; returned by the gptel response. When we modify the post-response
        ;; region, it ruins the gptel text property, so we add it back manually
        ;; here taking into account the full range of the new response content.
        (add-text-properties start new-end '(gptel response))
        (md/fontify-buffer))))


  (defun md/gptel-context-remove ()
    "gptel doesn't provide a way to remove all context without
interacting with the context buffer.

This provides a shorthand to do that including any highlights in buffers."
    (interactive)
    (require 'gptel-context)
    (gptel-context-remove-all)
    (message "Removed all gptel context"))

  (defun md/gptel-context-dwim ()
    "Add context.
gptel provides an add dwim function but I don't like how it behaves."
    (interactive)
    (require 'gptel-context)
    (cond
     ;; If the region is active
     ((use-region-p)
      (gptel-context--add-region (current-buffer)
                                 (region-beginning)
                                 (region-end))
      (deactivate-mark))
     ;; If the buffer is not narrowed and is visiting a file
     ((and (not (buffer-narrowed-p))
           (buffer-file-name))
      (gptel-add-file (buffer-file-name)))
     ;; If the buffer is narrowed or is not visiting a file
     (t
      (gptel-add))))

  (defun md/gptel-rewrite-code ()
    "Rewrite the active region using gptel.
Gptel provides a rewrite feature, but it makes you interact with it
through the menu to accept/reject changes, and I just want something
simple that rewrites the region."
    (interactive)
    (require 'gptel)
    (if (use-region-p)
        (let ((bounds (cons (region-beginning) (region-end))))
          (gptel-request
              (buffer-substring-no-properties (car bounds) (cdr bounds)) ; the prompt
            :system "You are a code-producing machine. Respond only with the replacement version of the code: NEVER RETURN MARKDOWN,
EXTRA FORMATTING OR ANY OTHER EXPLANATION. Keep the user's original comments in your response as much as possible."
            :buffer (current-buffer)
            :context (cons (set-marker (make-marker) (car bounds))
                           (set-marker (make-marker) (cdr bounds)))
            :callback
            (lambda (response info)
              ;; Anything else non-nil is reasoning or an abort notice
              (cond
               ((not response)
                (message "ChatGPT response failed with: %s" (plist-get info :status)))
               ((stringp response)
                (let* ((bounds (plist-get info :context))
                       (beg (car bounds))
                       (end (cdr bounds))
                       (buf (plist-get info :buffer)))
                  (with-current-buffer buf
                    (save-excursion
                      (goto-char beg)
                      (kill-region beg end)
                      (insert response)
                      (set-marker beg nil)
                      (set-marker end nil)
                      (message "Rewrote region. Original region saved to kill-ring.")))))))))
      (message "Not in region")))

  (defun md/gptel-send ()
    "Call gptel-send, but only if a topic is set. This is to prevent
accidentally calling it in buffers that I don't want to share."
    (interactive)
    (if (derived-mode-p 'org-mode)
        (let* ((gptel-topic (org-entry-get (point) "GPTEL_TOPIC" t))
               ;; When in a standard org buffer (rather than the gptel minor mode),
               ;; gptel doesn't insert the usual prompt/response prefix. I find this useful,
               ;; so I do want it if I'm in org-mode.
               (gptel-stream t))
          (if gptel-topic
              (gptel-send)
            (message "needs GPTEL_TOPIC property")))
      (gptel-send)))

  (defun md/gptel-org-properties ()
    "Insert a topic and properties. Generally I only plan to use gptel for org
buffers that have this set"
    (interactive)
    (require 'gptel-org)
    ;; Rather than calling gptel-org-set-topic, which is always interactive,
    ;; we just insert the org property directly.
    (org-set-property
     "GPTEL_TOPIC"
     (downcase
      (truncate-string-to-width
       (substring-no-properties
        (replace-regexp-in-string
         "\\s-+" "-"
         (org-get-heading)))
       50)))
    ;; Store the gptel prompt and model etc. This makes it easy to edit
    ;; if I want to use something different to default.
    (call-interactively 'gptel-org-set-properties))


  :custom
  (gptel-default-mode 'org-mode "Use org in the chat buffer")
  (gptel-log-level 'info "Log requests and responses to buffer")
  (gptel-prompt-prefix-alist
   '((markdown-mode . "### ")
     (org-mode . "----- [user]\n\n")
     (text-mode . "### "))
   "Use a clearer prompt/response divider for org")
  (gptel-response-prefix-alist
   '((markdown-mode . "")
     (org-mode . "----- [assistant]\n\n")
     (text-mode . ""))
   "Use a clearer prompt/response divider for org")

  (gptel-post-response-functions '(md/gptel-post-response))

  (gptel-model 'gpt-4o-mini)
  (gptel-system-prompt
   "You are a large language model living in Emacs and a helpful assistant. Respond concisely. Never use org headings in your response. Always put newlines between list elements.")

  :config
  ;; gptel only creates a backend on the first request, but
  ;; `gptel-org-set-properties' needs one before that
  (setq gptel-backend (gptel-make-openai "ChatGPT" :key 'gptel-api-key :stream t))

  :md/bind ((:map (org-mode-map)
                  ("C-c <RET>" . md/gptel-send))
            (:map (md/leader-map)
                  ("G <RET>" . md/gptel-send)
                  ("Gk" . md/gptel-goto-previous)
                  ("Gj" . md/gptel-goto-next)
                  ("Gt" . md/gptel-org-properties)
                  ("G+" . md/gptel-context-dwim)
                  ("G-" . md/gptel-context-remove)
                  ("GR" . md/gptel-rewrite-code)
                  ("GG" . md/gptel-same-window))))

(use-package server
  :config (when (not (server-running-p))
            (server-start)))

(use-package emacs
  :init
  (defconst md/dotfiles-init-local-path "~/.local.el")
  (md/maybe-native-compile-and-load md/dotfiles-init-local-path t)
  (defun md/dotfiles-edit-init-local ()
    (interactive)
    (find-file md/dotfiles-init-local-path))
  :md/bind ((:map (md/leader-map)
                  ("vl" . md/dotfiles-edit-init-local))))

(message "end of init.el")
