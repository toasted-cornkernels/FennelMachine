(defun spacehammer/alert (message)
  "shows Hammerspoon's hs.alert popup with a MESSAGE"
  (when (and message (eq system-type 'darwin))
    (call-process
     (executable-find "hs")
     nil 0 nil "-c" (format "hs.alert.show(%S, 2)" message))))

(defun spacehammer/fix-frame ()
  "Fix Emacs frame. It may be necessary when screen size changes.

Sometimes zoom-frm functions would leave visible margins around the frame."
  (let* ((geom (frame-monitor-attribute 'geometry))
         (height (- (nth 3 geom) 2))
         (width (nth 2 geom))
         (fs-p (frame-parameter nil 'fullscreen))
         (frame (selected-frame))
         (x (nth 0 geom))
         (y (nth 1 geom)))
    (when (member fs-p '(fullboth maximized))
      (set-frame-position frame x y)
      (set-frame-height frame height nil t)
      (set-frame-width frame width nil t))
    (when (frame-parameter nil 'full-width)
      (set-frame-width frame width nil t)
      (set-frame-parameter nil 'full-width nil))
    (when (frame-parameter nil 'full-height)
      (set-frame-height frame height nil t)
      (set-frame-parameter nil 'full-height nil))))

(defun spacehammer/move-frame-one-display (direction)
  "Moves current Emacs frame to another display at given DIRECTION

DIRECTION - can be North, South, West, East"
  (let* ((hs (executable-find "hs"))
         (cmd (concat "hs.window.focusedWindow():moveOneScreen" direction "()")))
    (call-process hs nil 0 nil "-c" cmd)
    (spacehammer/fix-frame)))

(defun spacehammer/switch-to-app (pid)
  "Using third party tools tries to switch to the app with the given PID"
  (when (and pid (eq system-type 'darwin))
    (call-process (executable-find "hs") nil 0 nil "-c"
                  (concat "require(\"emacs\").switchToApp (\"" pid "\")"))))

(defvar spacehammer/edit-with-emacs-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") 'spacehammer/finish-edit-with-emacs)
    (define-key map (kbd "C-c C-k") 'spacehammer/cancel-edit-with-emacs)
    map))

(define-minor-mode spacehammer/edit-with-emacs-mode
  "Minor mode enabled on buffers opened by spacehammer/edit-by-emacs"
  :init-value nil
  :lighter " editwithemacs"
  :keymap spacehammer/edit-with-emacs-mode-map)

(defvar spacehammer/edit-with-emacs-hook nil
  "Hook for when edit-with-emacs buffer gets activated.
   Hook function must accept arguments:
    - buffer-name - the name of the edit buffer
    - pid         - PID of the app that invoked Edit-with-Emacs
    - title       - title of the app that invoked Edit-with-Emacs")

(defvar spacehammer/before-finish-edit-with-emacs-hook nil
  "Hook for when edit-with-emacs is finished and dedicated buffer and frame are about to get killed.
   Hook function must accept arguments:
    - buffer-name - the name of the edit buffer
    - pid         - PID of the app that invoked Edit-with-Emacs")

(defvar spacehammer/before-cancel-edit-with-emacs-hook nil
  "Hook for when edit-with-emacs is canceled and dedicated buffer and frame are about to get killed.
   Hook function must accept arguments:
    - buffer-name - the name of the edit buffer
    - pid         - PID of the app that invoked Edit-with-Emacs")

(defun spacehammer/edit-with-emacs (&optional pid title screen)
  "Edit anything with Emacs

PID is a pid of the app (the caller is responsible to set that right)
TITLE is a title of the window (the caller is responsible to set that right)"
  (setq systemwide-edit-previous-app-pid pid)
  (select-frame-by-name "edit")
  (set-frame-position nil 400 400)
  (set-frame-size nil 800 600 t)

  (let* ((buf-name (concat "*edit-with-emacs " title " *"))
         (buffer (get-buffer-create buf-name)))
    (unless (bound-and-true-p global-edit-with-emacs-mode)
      (global-edit-with-emacs-mode 1))
    (with-current-buffer buffer
      (put 'spacehammer--caller-pid 'permanent-local t)
      (setq-local spacehammer--caller-pid pid)
      (delete-region (point-min) (point-max))
      (clipboard-yank)
      (deactivate-mark)
      (delete-other-windows)
      (spacehammer/edit-with-emacs-mode 1))
    (switch-to-buffer buffer)
    (run-hook-with-args 'spacehammer/edit-with-emacs-hook buf-name pid title))
  (when (and pid (eq system-type 'darwin))
    (call-process
     (executable-find "hs") nil 0 nil "-c"
     (concat "require(\"emacs\").editWithEmacsCallback(\""
             pid "\",\"" title "\",\"" screen "\")"))))

(defun spacehammer/turn-on-edit-with-emacs-mode ()
  "Turn on `spacehammer/edit-with-emacs-mode' if the buffer derives from that mode"
  (when (string-match-p "*edit-with-emacs" (buffer-name (current-buffer)))
    (spacehammer/edit-with-emacs-mode t)))

(define-global-minor-mode global-edit-with-emacs-mode
  spacehammer/edit-with-emacs-mode spacehammer/turn-on-edit-with-emacs-mode)

(defvar systemwide-edit-previous-app-pid nil
  "Last app that invokes `spacehammer/edit-with-emacs'.")

(defvar spacehammer--caller-pid nil
  "Buffer-local process ID of the app that invoked the edit buffer.")

(defun spacehammer/finish-edit-with-emacs ()
  (interactive)
  (let ((caller-pid (or spacehammer--caller-pid
                        systemwide-edit-previous-app-pid)))
    (run-hook-with-args
     'spacehammer/before-finish-edit-with-emacs-hook
     (buffer-name (current-buffer))
     caller-pid)

    (clipboard-kill-ring-save (point-min) (point-max))
    (kill-buffer)
    (delete-frame)
    (call-process (executable-find "hs") nil 0 nil "-c"
                  (concat "require(\"emacs\").switchToAppAndPasteFromClipboard (\""
                          caller-pid "\")"))
    (setq systemwide-edit-previous-app-pid nil)))

(defun spacehammer/cancel-edit-with-emacs ()
  (interactive)
  (let ((caller-pid (or spacehammer--caller-pid
                        systemwide-edit-previous-app-pid)))
    (run-hook-with-args
     'spacehammer/before-cancel-edit-with-emacs-hook
     (buffer-name (current-buffer))
     caller-pid)

    (kill-buffer)
    (delete-frame)
    (spacehammer/switch-to-app caller-pid)
    (setq systemwide-edit-previous-app-pid nil)))

;;;; System-wide org capture
(defvar systemwide-capture-previous-app-pid nil
  "Last app that invokes `spacehammer/activate-capture-frame'.")

(defun spacehammer/activate-capture-frame (&optional pid title keys)
  "Run ‘org-capture’ in capture frame.

PID is a pid of the app (the caller is responsible to set that right)
TITLE is a title of the window (the caller is responsible to set that right)
KEYS is a string associated with a template (will be passed to `org-capture')"
  (setq systemwide-capture-previous-app-pid pid)
  (select-frame-by-name "capture")
  (set-frame-position nil 400 400)
  (set-frame-size nil 1000 400 t)
  (switch-to-buffer (get-buffer-create "*scratch*"))
  ;; On abort or error, close the frame before returning to the caller app;
  ;; otherwise deleting the frame afterwards re-activates Emacs.
  (condition-case err
      (org-capture nil keys)
    ((error quit)
     (delete-frame)
     (spacehammer/switch-to-app pid)
     (let ((message (error-message-string err)))
       (unless (member message '("Abort" "Quit" ""))
         (spacehammer/alert (concat "org-capture: " message))))
     (signal (car err) (cdr err)))))

(defadvice org-switch-to-buffer-other-window
    (after supress-window-splitting activate)
  "Delete the extra window if we're in a capture frame."
  (if (equal "capture" (frame-parameter nil 'name))
      (delete-other-windows)))

(defadvice org-capture-finalize
    (after delete-capture-frame activate)
  "Advise capture-finalize to close the frame."
  (when (and (equal "capture" (frame-parameter nil 'name))
             (not (eq this-command 'org-capture-refile)))
    (spacehammer/switch-to-app systemwide-capture-previous-app-pid)
    (delete-frame)))

(defadvice org-capture-refile
    (after delete-capture-frame activate)
  "Advise ‘org-refile’ to close the frame."
  (delete-frame))

(defadvice user-error
    (before before-user-error activate)
  "Advice"
  (when (equal (buffer-name) "*Org Select*")
    (spacehammer/switch-to-app systemwide-capture-previous-app-pid)))

;;;; Running commands for Hammerspoon's emacs-mode
(defun spacehammer--load-command-library (command)
  "Load the library named by the longest prefix of COMMAND, e.g. gptel for
`gptel-abort', when COMMAND is neither defined nor autoloaded."
  (let ((parts (butlast (split-string (symbol-name command) "-"))))
    (while (and parts (not (commandp command)))
      (let ((library (string-join parts "-")))
        (when (locate-library library)
          (require (intern library) nil t)))
      (setq parts (butlast parts)))))

(defun spacehammer--run-command (command)
  "Run COMMAND interactively, reporting errors in the echo area.

Timers don't make the selected window's buffer current, so do it here, as
the command loop does; otherwise COMMAND acts on an arbitrary buffer."
  (set-buffer (window-buffer (selected-window)))
  (condition-case err
      (progn
        (unless (commandp command)
          (spacehammer--load-command-library command))
        (if (not (commandp command))
            (message "%s is not defined" command)
          (setq this-command command
                real-this-command command)
          (command-execute command 'record)))
    (error (message "%s" (error-message-string err)))))

(defun spacehammer/run-command (command)
  "Run COMMAND as M-x would, in the selected frame.

A timer runs it from the command loop rather than the server connection, so
emacsclient returns at once and COMMAND can prompt in the minibuffer."
  (run-at-time 0 nil #'spacehammer--run-command command))

;;;; Theme sync: Hammerspoon's theme follows Emacs'
(require 'color)

(defconst spacehammer--theme-faces
  '((bg default :background)
    (fg default :foreground)
    (key which-key-key-face :foreground font-lock-keyword-face)
    (prefix which-key-group-description-face :foreground minibuffer-prompt)
    (dim shadow :foreground font-lock-comment-face)
    (selection vertico-current :background hl-line region)
    (match lazy-highlight :background isearch)
    (mode-line mode-line :background)
    (error error :foreground)
    (warning warning :foreground)
    (cursor cursor :background)
    (red ansi-color-red :foreground)
    (green ansi-color-green :foreground)
    (yellow ansi-color-yellow :foreground)
    (blue ansi-color-blue :foreground)
    (magenta ansi-color-magenta :foreground)
    (cyan ansi-color-cyan :foreground))
  "Colours sent to Hammerspoon: (ROLE FACE ATTRIBUTE FALLBACK-FACE...).")

(defun spacehammer--face-color (face attribute)
  "FACE's ATTRIBUTE (with inheritance) as #rrggbb, or nil."
  (when (facep face)
    (let ((color (face-attribute face attribute nil t)))
      (when (and (stringp color) (not (string-prefix-p "unspecified" color)))
        (when-let* ((rgb (color-name-to-rgb color)))
          (apply #'color-rgb-to-hex (append rgb '(2))))))))

(defun spacehammer--theme-colors ()
  "The current theme's colours, as a Lua table literal."
  (concat
   "{"
   (mapconcat
    (pcase-lambda (`(,role ,face ,attribute . ,fallbacks))
      (when-let* ((color (seq-some (lambda (f) (spacehammer--face-color f attribute))
                                   (cons face fallbacks))))
        (format "[%S]=%S," (symbol-name role) color)))
    spacehammer--theme-faces "")
   "}"))

(defun spacehammer-push-theme ()
  "Tell Hammerspoon the enabled Emacs theme and its colours."
  (interactive)
  (when-let* ((hs (executable-find "hs")))
    (call-process hs nil 0 nil "-c"
                  (format "require('lib.theme')['from-emacs'](%S, %s)"
                          (if custom-enabled-themes
                              (symbol-name (car custom-enabled-themes))
                            "")
                          (spacehammer--theme-colors)))))

(defvar spacehammer--theme-timer nil)

(defun spacehammer--schedule-push-theme (&rest _)
  "Push the theme once the current switch (enable, then disable the others)
is done, and only once for a burst such as consult-theme's previews."
  (when (timerp spacehammer--theme-timer)
    (cancel-timer spacehammer--theme-timer))
  (setq spacehammer--theme-timer
        (run-at-time 0.1 nil #'spacehammer-push-theme)))

(define-minor-mode spacehammer-theme-sync-mode
  "Keep Hammerspoon's theme in step with Emacs' (when it is set to follow
Emacs): every enabled or disabled theme is pushed to it."
  :global t
  (if spacehammer-theme-sync-mode
      (progn
        (advice-add 'enable-theme :after #'spacehammer--schedule-push-theme)
        (advice-add 'disable-theme :after #'spacehammer--schedule-push-theme)
        (spacehammer--schedule-push-theme))
    (advice-remove 'enable-theme #'spacehammer--schedule-push-theme)
    (advice-remove 'disable-theme #'spacehammer--schedule-push-theme)))

(provide 'spacehammer)

;;; spacehammer.el ends here
