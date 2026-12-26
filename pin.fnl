"
Always on top: pin a window so it stays above all others (⌘SPC w t).

macOS lets an app float only its own windows, so bin/pin-window.swift, built
on first use with the Xcode command line tools, floats a live copy of the
pinned window (ScreenCaptureKit, hence Hammerspoon's Screen Recording
permission) over every other window while something covers it. The copy
hides when nothing does; clicking it brings the real window forward. Pins
last until the window closes or is unpinned, and survive reloads.
"

(require-macros :lib.clojure)
(local {: keys
        : vals
        : keep
        : find-first
        : count
        : get
        : assoc
        : dissoc
        : update
        : conj
        : atom
        : deref
        : swap!
        : reset!} (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(local log (hs.logger.new :pin :info))

(local source (.. hs.configdir :/bin/pin-window.swift))
(local helper (.. (os.getenv :HOME) :/.cache/fennelmachine/pin-window))
(local setting :pin.windows)

;; Window id -> {:task :title}
(local pins (atom {}))
(local building (atom {:task nil :waiting []}))

(fn pidfile [] (.. (hs.fs.temporaryDirectory) :pin-window.pids))

(fn pinned []
  "Ids of the pinned windows."
  ;; keys, not seq: a map with window id 1 would pass for a vector.
  (or (keys (deref pins)) []))

(fn save []
  (let [ids (pinned)
        pids (keep (fn [pin]
                     (when (pin.task:isRunning) (pin.task:pid)))
                   (vals (deref pins)))]
    (hs.settings.set setting ids)
    (with-open [f (io.open (pidfile) :w)]
      (f:write (table.concat pids "\n")))))

(fn kill-leftovers []
  "Copies left behind by a reload would float with nobody to click through to."
  (when-let [f (io.open (pidfile))]
            (each [line (f:lines)]
              (let [pid (tonumber line)
                    (out ok) (when pid
                               (hs.execute (.. "/bin/ps -o command= -p " pid)))]
                (when (and ok (out:match "pin%-window"))
                  (hs.execute (.. "/bin/kill " pid))))) (f:close)
            (os.remove (pidfile))))

(fn stale? []
  (let [built (hs.fs.attributes helper :modification)
        written (hs.fs.attributes source :modification)]
    (or (not built) (and written (< built written)))))

(fn swiftc []
  "The Swift compiler of the selected Xcode or command line tools, or nil.
  Never /usr/bin/swiftc: without the tools, that shim pops up an installer."
  (let [(dir ok) (hs.execute "/usr/bin/xcode-select -p 2>/dev/null")
        dir (and ok (str.trim dir))]
    (when (and dir (not= dir ""))
      (find-first #(hs.fs.attributes $1)
                  [(.. dir :/usr/bin/swiftc)
                   (.. dir :/Toolchains/XcodeDefault.xctoolchain/usr/bin/swiftc)]))))

(fn unavailable [why quiet?]
  (log.w "can't pin windows:" why)
  (when (not quiet?)
    (minibuffer.message (.. "Always on top is unavailable: " why))))

(fn finish-build [code stderr]
  (let [{: waiting} (deref building)]
    (reset! building {:task nil :waiting []})
    (if (or (= code 0) (hs.fs.attributes helper))
        (do
          (when (not= code 0)
            (log.w "swiftc failed; using the previous build:" stderr))
          (doseq [w waiting] (w.then)))
        (do
          (log.e "swiftc:" stderr)
          (doseq [w waiting]
                 (unavailable "the helper didn't build; see the console"
                              w.quiet?))))))

(fn with-helper [then quiet?]
  "Call THEN once the helper is built, building it if the source is newer.
  Without a compiler (no Xcode tools, as on a managed Mac), an earlier build
  still works; with neither, say so (unless QUIET?) and do nothing."
  (let [compiler (and (stale?) (hs.fs.attributes source) (swiftc))]
    (if (not (stale?)) (then) (not compiler)
        (if (hs.fs.attributes helper) (then)
            (unavailable "it needs the Xcode command line tools (xcode-select --install)"
                         quiet?))
        (do
          (swap! building update :waiting conj {: then : quiet?})
          (when (not (. (deref building) :task))
            (when (not quiet?)
              (minibuffer.message "Building the window pinner…"))
            (hs.fs.mkdir (helper:match "(.*)/"))
            (let [(ok task) (pcall hs.task.new compiler #(finish-build $1 $3)
                                   [:-O :-swift-version :5 :-o helper source])]
              (swap! building assoc :task (and ok task))
              (when (not (and ok task (task:start)))
                (finish-build -1 (tostring task)))))))))

(fn unpin [id]
  (when-let [pin (get (deref pins) id)] (swap! pins dissoc id)
            (when (pin.task:isRunning) (pin.task:terminate)) (save)))

(fn on-line [id line]
  (if (= line :click) (when-let [win (hs.window.get id)] (win:focus))
      (line:match "^error ")
      (do
        (log.w id line)
        (minibuffer.message (.. "Couldn't pin the window: " (line:sub 7))))))

(fn start [id title]
  "Start the helper for window ID. Returns true if it started."
  (let [pending (atom "")
        task (atom nil)
        (ok made) (pcall hs.task.new helper
                         (fn [code _ stderr]
                           (when (= (?. (deref pins) id :task) (deref task))
                             (swap! pins dissoc id)
                             (save)
                             (when (not= code 0)
                               (log.w "pin-window exited" code stderr))))
                         (fn [_ stdout _]
                           (let [buffered (.. (deref pending) stdout)
                                 cut (or (buffered:match ".*()\n") 1)]
                             (reset! pending (buffered:sub cut))
                             (doseq [line
                                     (str.re-seq "[^\n]+"
                                                 (buffered:sub 1 (- cut 1)))]
                                    (on-line id line)))
                           true) [(tostring id)])]
    (reset! task (and ok made))
    (if (and (deref task) (: (deref task) :start))
        (do
          (swap! pins assoc id {:task (deref task) : title})
          (save)
          true)
        (do
          (log.w "couldn't start pin-window:" (tostring made))
          false))))

(fn pin-later [id title quiet?]
  (if (not (hs.screenRecordingState))
      (unavailable "Hammerspoon needs Screen Recording (System Settings › Privacy & Security)"
                   quiet?)
      (with-helper (fn []
                     (when (and (hs.window.get id) (not (get (deref pins) id)))
                       (if (start id title)
                           (when (not quiet?)
                             (minibuffer.message (.. "Always on top: " title)))
                           (unavailable "the helper didn't start; see the console"
                                        quiet?))))
        quiet?)))

(fn pin [win]
  (let [title (or (win:title) "")]
    (pin-later (win:id) (if (= title "") (: (win:application) :name) title))))

(fn toggle []
  "Pin the focused window on top of all others, or unpin it."
  (let [win (hs.window.focusedWindow)]
    (if (not win) (minibuffer.message "No window to pin")
        (get (deref pins) (win:id))
        (do
          (unpin (win:id))
          (minibuffer.message "No longer on top")) (pin win))))

(fn unpin-all []
  "Unpin every pinned window."
  (let [ids (pinned)
        n (count ids)]
    (doseq [id ids] (unpin id))
    (minibuffer.message (if (= n 0)
                            "No pinned windows"
                            (.. "Unpinned " n " window" (if (= n 1) "" :s))))))

(fn init []
  (kill-leftovers)
  (doseq [id (or (hs.settings.get setting) [])]
         (when-let [win (hs.window.get id)]
                   (pin-later id (or (win:title) "") true)))
  (save)
  ;; Window id -> pin, kept current.
  (setmetatable {} {:__index #(. (deref pins) $2)
                    :__pairs #(pairs (deref pins))}))

{: init : toggle : unpin-all : pinned}
