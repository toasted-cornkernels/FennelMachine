(require-macros :lib.clojure)
(ns emacs
  (:require [lib.core :refer [find-first mapcat keep]]))

(def log (hs.logger.new "emacs.fnl" "warning"))

(defn find-emacsclient
  "Homebrew's prefix is /opt/homebrew on Apple Silicon and /usr/local on Intel;
  Nix profiles live elsewhere. Fall back to the login shell's PATH."
  []
  (or (find-first #(hs.fs.attributes $1)
                  ["/opt/homebrew/bin/emacsclient"
                   "/usr/local/bin/emacsclient"
                   (.. "/etc/profiles/per-user/" (os.getenv "USER")
                       "/bin/emacsclient")
                   "/run/current-system/sw/bin/emacsclient"])
      (let [(out ok) (hs.execute "command -v emacsclient" true)
            path (and ok (out:match "^%s*(.-)%s*$"))]
        (when (and path (not= path "")) path))))

(def emacsclient-path (find-emacsclient))

(defn elisp
  "Wrap FORM so spacehammer.el (shipped with this config) is loaded first."
  [form]
  (.. "(progn (unless (featurep 'spacehammer) (load "
      (string.format "%q" (.. hs.configdir "/spacehammer.el"))
      " nil t)) " form ")"))

(defn failure
  "What went wrong in an emacsclient run that exited with CODE and STDERR."
  [code stderr]
  (cond
    (= code nil) "emacsclient not found"
    (or (stderr:find "can't connect" 1 true)
        (stderr:find "can't find socket" 1 true)
        (stderr:find "No socket" 1 true))
    "Emacs isn't running its server: M-x server-start"
    :else (.. "emacsclient failed: "
              (or (stderr:match "[^\n]+") (.. "exit code " code)))))

(defn emacsclient
  "Run emacsclient with ARGS (no shell involved); log failures to the console.
  ON-EXIT, if given, is called with the exit code, stdout and stderr (code nil
  without emacsclient). Without it, failures are also shown in the echo area."
  [args on-exit]
  (fn report [code stdout stderr]
    (when (and (not on-exit) (not= code 0))
      ((. (require :lib.minibuffer) :message) (failure code stderr)))
    (when on-exit (on-exit code stdout stderr)))
  (if (not emacsclient-path)
      (do (log.w "emacsclient not found; install Emacs or add it to PATH")
          (report nil "" ""))
      (: (hs.task.new emacsclient-path
                      (fn [code stdout stderr]
                        (when (not= code 0)
                          (log.w (.. "emacsclient failed (" code "): " stderr
                                     stdout)))
                        (report code stdout stderr)
                        true)
                      args)
         :start)))

(defn capture
  "Activates org-capture"
  [is-note]
  (let [window (hs.window.focusedWindow)
        pid (if window (tostring (: window :pid)) "")
        title (if window (: window :title) "")
        form (string.format "(spacehammer/activate-capture-frame %q %q %s)"
                            pid title (if is-note "\"z\"" "nil"))]
    (hs.timer.doAfter 0.1
                      #(emacsclient ["-c" "-F" "((name . \"capture\"))"
                                     "-e" (elisp form)]))))

(defn edit-with-emacs
  "Executes emacsclient, evaluating a special elisp function in spacehammer.el
   (loaded on demand), passing PID, title and display-id of the caller."
  []
  (let [current-app (: (hs.window.focusedWindow) :application)
        form (string.format "(spacehammer/edit-with-emacs %q %q %q)"
                            (tostring (: current-app :pid))
                            (: current-app :title)
                            (tostring (: (hs.screen.mainScreen) :id)))
        prev (hs.pasteboard.changeCount)
        _ (hs.eventtap.keyStroke [:cmd] :c)
        next (hs.pasteboard.changeCount)]
    (when (= prev next)         ; Pasteboard was not updated so no text was selected
      (hs.eventtap.keyStroke [:cmd] :a)  ; select all
      (hs.eventtap.keyStroke [:cmd] :c)  ; copy
      )
    (emacsclient ["-c" "-F" "((name . \"edit\"))" "-e" (elisp form)])))

(defn edit-with-emacs-callback
  "Don't remove! - this is callable from Emacs
   See: `spacehammer/edit-with-emacs` in spacehammer.el"
  [pid title screen]
  (let [emacs-app   (hs.application.find :Emacs)
        edit-window (: emacs-app :findWindow :edit)
        scr         (hs.screen.find (tonumber screen))
        windows     (require :windows)]
    (when (and edit-window scr)
      (: edit-window :moveToScreen scr)
      (: windows :center-window-frame))))

(defn run-emacs-fn
  "Evaluates the elisp FORM (a string) in the running Emacs."
  [form]
  (emacsclient ["-e" (elisp form)]))

(defn run-command
  "
  Run the interactive Emacs COMMAND (a symbol name) as M-x would, in the
  selected frame, via spacehammer/run-command. spacehammer.el is reloaded if
  an older copy without that function is already loaded.
  "
  [command]
  (emacsclient
   ["-e"
    (string.format "(progn (unless (fboundp 'spacehammer/run-command) (load %q nil t)) (spacehammer/run-command '%s))"
                   (.. hs.configdir "/spacehammer.el") command)]))

(defn commands-for
  "
  Mode commands for every leaf of KEYMAP whose command id is emacs.NAME: each
  runs the Emacs command NAME. The keymap is the only list of commands.
  "
  [keymap]
  (letfn [(leaves [nodes]
            (mapcat (fn [node] (if node.items (leaves node.items) [node]))
                    nodes))]
    (into {} (keep (fn [node]
                     (when-let [name (and node.command
                                          (node.command:match "^emacs%.(.+)$"))]
                       [node.command {:title name :fn #(run-command name)}]))
                   (leaves keymap)))))

(defn full-screen
  "Switches to current instance of GUI Emacs and makes its frame fullscreen"
  []
  (hs.application.launchOrFocus :Emacs)
  (run-emacs-fn "(progn (set-frame-parameter nil 'fullscreen 'fullboth) (spacehammer/fix-frame))"))

(defn vertical-split-with-emacs
  "Creates vertical split with Emacs window sitting next to the current app"
  []
  (let [windows    (require :windows)
        cur-app    (some-> (hs.window.focusedWindow) (: :application) (: :name))
        rect-left  [0  0 .5  1]
        rect-right [.5 0 .5  1]]
    ;; A fullscreen (fullboth) frame snaps back when resized, so release it first.
    (run-emacs-fn "(set-frame-parameter nil 'fullscreen nil)")
    (hs.timer.doAfter
     .2
     (fn []
       (if (= cur-app :Emacs)
           (do
             (windows.rect rect-left)
             (windows.jump-to-last-window)
             (windows.rect rect-right))
           (do
             (windows.rect rect-right)
             (hs.application.launchOrFocus :Emacs)
             (windows.rect rect-left)))))))

(defn switch-to-app
  "Don't remove! - this is callable from Emacs See: `spacehammer/switch-to-app`
   in spacehammer.el "
  [pid]
  (when-let [app (hs.application.applicationForPID (tonumber pid))]
    (: app :activate)))

(defn switch-to-app-and-paste-from-clipboard
  "Don't remove! - this is callable from Emacs See:
   `spacehammer/finish-edit-with-emacs` in spacehammer.el."
  [pid]
  (when-let [app (hs.application.applicationForPID (tonumber pid))]
    (: app :activate)
    (hs.timer.doAfter
     0.001
     (fn [] (: app :selectMenuItem [:Edit :Paste])))))

(defn maximize
  "Maximizes Emacs GUI window after a short delay."
  []
  (hs.timer.doAfter
   1.5
   (fn []
     (let [app     (hs.application.find :Emacs)
           windows (require :windows)
           modal   (require :lib.modal)]
       (when app
         (: app :activate)
         (windows.maximize-window-frame))))))

{:capture                          capture
 :commands-for                     commands-for
 :edit-with-emacs                  edit-with-emacs
 :editWithEmacsCallback            edit-with-emacs-callback
 :emacsclient                      emacsclient
 :emacsclient-failure              failure
 :full-screen                      full-screen
 :maximize                         maximize
 :note                             (fn [] (capture true))
 :run-command                      run-command
 :switchToApp                      switch-to-app
 :switchToAppAndPasteFromClipboard switch-to-app-and-paste-from-clipboard
 :vertical-split-with-emacs        vertical-split-with-emacs}
