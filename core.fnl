(hs.ipc.cliInstall)

; ensure CLI installed

(require-macros :lib.clojure)
(ns core
  (:require [fennel]
            lib.globals
            [lib.core :refer [includes? map some]]
            [lib.string :as str]))

(import-macros {: afn : defadvice} :lib.advice.macros)

;; Add compatability with spoons as the spoon global may not exist at
;; this point until a spoon is loaded. It will exist if a spoon is
;; loaded from init.lua

(global spoon (or _G.spoon {}))

;; Make ~/.hammerspoon folder override repo files
(def homedir (os.getenv :HOME))
(def customdir (.. homedir :/.hammerspoon))
(tset fennel :path (.. customdir "/?.fnl;" fennel.path))

(def log (hs.logger.new "\tcore.fnl\t" :debug))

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

(defn file-exists?
  "Determine if a file exists and is readable.
   Takes a file path string
   Returns true if file is readable"
  [filepath]
  (let [file (io.open filepath :r)]
    (when file
      (io.close file))
    (not= file nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; create custom config file if it doesn't exist
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; auto reload config
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn source-filename? [file]
  (not (string.match file ".#")))
; if starts with \".#\" then it's an emacs backup file

(defn source-extension? [file]
  (let [ext (str.split file "%p" {:pattern true})]
    (and (or (includes? ext :fnl) (includes? ext :lua))
         (not (string.match file "-test%..*$")))))

(defn source-updated?
  "Determine if a file is a valid source file that we can load. Takes a
  file string path. Returns true if file is not an emacs backup and is
  a .fnl or .lua type."
  [file]
  (and (source-filename? file) (source-extension? file)))

(defn config-reloader
  " If the list of files contains some hammerspoon or spacehammer source
  files: reload hammerspoon Takes a list of files from our config file
  watcher.  Performs side effect of reloading hammerspoon.  Returns
  nil"
  [files]
  (when (some source-updated? files)
    (hs.console.clearConsole)
    (hs.reload)))

(defn watch-files
  " Watches hammerspoon or spacehammer source files. When a file updates
  we reload hammerspoon.  Takes a directory to watch.  Returns a
  function to stop the watcher."
  [dir]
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

(def config (require :config))

;; Initialize our modules that depend on config
(def modules [:lib.hyper :vim :windows :lib.bind :lib.modal :lib.apps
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
(global resources (into {}
                       (map (fn [path]
                              (let [module (require path)]
                                [path (module.init config)]))
                            modules)))

