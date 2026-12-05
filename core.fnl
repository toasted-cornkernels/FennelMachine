(hs.ipc.cliInstall)

; ensure CLI installed

(local fennel (require :fennel))
(require :lib.globals)
(local {: contains? : for-each : map : merge : reduce : split : some}
       (require :lib.functional))

(local atom (require :lib.atom))
(require-macros :lib.macros)
(require-macros :lib.advice.macros)

;; Add compatability with spoons as the spoon global may not exist at
;; this point until a spoon is loaded. It will exist if a spoon is
;; loaded from init.lua

(global spoon (or _G.spoon {}))

;; Make ~/.hammerspoon folder override repo files
(local homedir (os.getenv :HOME))
(local customdir (.. homedir :/.hammerspoon))
(tset fennel :path (.. customdir "/?.fnl;" fennel.path))

(local log (hs.logger.new "\tcore.fnl\t" :debug))

;; Record each hotkey's chord, callback and origin for the describe commands.
;; Must run before anything binds a key.
((. (require :lib.hotkeys) :install))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; defaults
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(set hs.hints.style :vimperator)
(set hs.hints.showTitleThresh 4)
(set hs.hints.titleMaxSize 10)
(set hs.hints.fontSize 30)
(set hs.window.animationDuration 0)

"
alert :: str, { style }, seconds -> nil
Shows a message in the echo area at the bottom of the screen for a specified
duration, like Emacs' `message`. STYLE is accepted for compatibility with
hs.alert and ignored.
Returns nil. This function causes side-effects.
"

(global alert
        (afn alert [str style seconds]
             ((. (require :lib.minibuffer) :message) str seconds)))

(global fw hs.window.focusedWindow)

(global pprint (fn [x] (print (fennel.view x))))

(global get-config
        (afn get-config []
             "Returns the global config object, or error if called early"
             (error "get-config can only be called after all modules have initialized")))

(fn file-exists? [filepath]
  "Determine if a file exists and is readable.
   Takes a file path string
   Returns true if file is readable"
  (let [file (io.open filepath :r)]
    (when file
      (io.close file))
    (not= file nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; create custom config file if it doesn't exist
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn copy-file [source dest]
  "Copies the contents of a source file to a destination file.
   Takes a source file path and a destination file path.
   Returns nil"
  (let [default-config (io.open source :r)
        custom-config (io.open dest :a)]
    (each [line _ (: default-config :lines)]
      (: custom-config :write (.. line "\n")))
    (: custom-config :close)
    (: default-config :close)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; auto reload config
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn source-filename? [file]
  (not (string.match file ".#")))
; if starts with \".#\" then it's an emacs backup file

(fn source-extension? [file]
  (let [ext (split "%p" file)]
    (and (or (contains? :fnl ext) (contains? :lua ext))
         (not (string.match file "-test%..*$")))))

(fn source-updated? [file]
  "Determine if a file is a valid source file that we can load. Takes a
  file string path. Returns true if file is not an emacs backup and is
  a .fnl or .lua type."
  (and (source-filename? file) (source-extension? file)))

(fn config-reloader [files]
  " If the list of files contains some hammerspoon or spacehammer source
  files: reload hammerspoon Takes a list of files from our config file
  watcher.  Performs side effect of reloading hammerspoon.  Returns
  nil"
  (when (some source-updated? files)
    (hs.console.clearConsole)
    (hs.reload)))

(fn watch-files [dir]
  " Watches hammerspoon or spacehammer source files. When a file updates
  we reload hammerspoon.  Takes a directory to watch.  Returns a
  function to stop the watcher."
  (let [watcher (hs.pathwatcher.new dir config-reloader)]
    (: watcher :start)
    (fn []
      (: watcher :stop))))

;; Create a global config-files-watcher. Calling it stops the default watcher
(global config-files-watcher (watch-files hs.configdir))

(when (file-exists? (.. customdir :/config.fnl))
  (global custom-files-watcher (watch-files customdir)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Load custom init.fnl file (if it exists)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let [custom-init-file (.. customdir :/init.fnl)]
  (when (file-exists? custom-init-file)
    (fennel.dofile custom-init-file)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialize core modules
;; - Requires each module
;; - Calls module.init and provides config.fnl table
;; - Stores global reference to all initialized resources to prevent garbage
;;   collection.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local config (require :config))

;; Initialize our modules that depend on config
(local modules [:lib.hyper :vim :windows :apps :lib.bind :lib.modal :lib.apps
                :lib.modes :clipboard :buffers :spaces :launcher
                :pin])

(defadvice get-config-impl
  []
  :override
  get-config
  "Returns global config obj"
  config)

;; Create a global reference so services like hs.application.watcher
;; do not get garbage collected.
(global resources (->> modules
                       (map (fn [path]
                              (let [module (require path)]
                                {path (module.init config)})))
                       (reduce #(merge $1 $2) {})))

