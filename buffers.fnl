"Buffers, windows and apps, as in Emacs: a buffer is a tab, or a window
without tabs, and a window is a macOS window showing one of its tabs. Switch to
a buffer, a window or an app by name, cycle the focused window's tabs, return
to the last app or window, hide (bury) an app, list the apps ibuffer-style,
and quit, force quit or relaunch an app."

(require-macros :lib.clojure)
(local minibuffer (require :lib.minibuffer))
(local str (require :lib.string))
(local modeline (require :lib.modeline))
(local {: map
        : filter
        : remove
        : concat
        : mapcat
        : reduce
        : some
        : find-first
        : index-of
        : sort-by
        : nth
        : count
        : empty?
        : seq
        : conj
        : atom
        : deref
        : reset!
        : swap!
        : assoc
        : dissoc} (require :lib.core))

(local relaunch-timeout 10)

;; Kept here so that the timer isn't garbage collected while it waits.
(local relaunch-timer (atom nil))

;; A window filter fills in asynchronously, so one is started by init.
;; Titled standard windows: no panels or untitled helper windows, but
;; minimized windows (whose subrole turns into AXDialog) and those on other
;; Spaces are included.
;; Kept active, the filter follows window events as they happen; a passive
;; one re-checks every window over Accessibility on each getWindows, which
;; held up switch-to-window by a few milliseconds per open window.
(local window-filter (atom nil))

(fn init []
  (when (not (deref window-filter))
    (reset! window-filter (-> (hs.window.filter.new false)
                              (: :setDefaultFilter
                                 {:allowRoles [:AXStandardWindow :AXDialog]
                                  :allowTitles 1})
                              (: :keepActive))))
  (deref window-filter))

(fn windows []
  "Standard windows, most recently focused first."
  (: (init) :getWindows hs.window.filter.sortByFocusedLast))

(fn same? [a b]
  (and a b (= (a:id) (b:id))))

(fn show [win]
  (let [app (win:application)]
    (when (and app (app:isHidden)) (app:unhide))
    (when (win:isMinimized) (win:unminimize))
    (win:focus)))

(local tab-timeout 0.2)

(fn ax-children [element]
  (when element
    (pcall #(element:setTimeout tab-timeout)))
  (or (-?> element (: :attributeValue :AXChildren)) []))

(fn tab-bar? [element]
  "Whether ELEMENT holds a window's tabs: AppKit's tab group, or Safari's tab
  bar."
  (or (= (element:attributeValue :AXRole) :AXTabGroup)
      (str.starts-with? (or (element:attributeValue :AXIdentifier) "") :TabBar)))

(fn read-tabs [win]
  (let [bar (find-first tab-bar?
                        (ax-children (hs.axuielement.windowElement win)))]
    (->> (ax-children bar)
         (filter #(= ($1:attributeValue :AXSubrole) :AXTabButton))
         (map #{:title (or ($1:attributeValue :AXTitle) "")
                :selected? (= ($1:attributeValue :AXValue) true)
                :element $1}))))

(fn window-tabs [win]
  "The tabs of WIN, {:title :selected? :element} tables, when it has more than
  one; otherwise []."
  (let [(ok? tabs) (pcall read-tabs win)]
    (if (and ok? (> (count tabs) 1)) tabs [])))

(fn buffer-entries [wins]
  "WINS, {:window :tabs :current?} tables most recent first, as the buffers to
  switch to, {:window :tab} tables: the buffer each window shows, then the tabs
  behind them, the current window's last."
  (let [shown (fn [w]
                {:window w.window
                 :tab (find-first #$1.selected? (or w.tabs []))})
        hidden (fn [w]
                 (map #{:window w.window :tab $1}
                      (remove #$1.selected? (or w.tabs []))))
        others (remove #$1.current? wins)
        current (filter #$1.current? wins)]
    (concat (map shown others) (mapcat hidden others) (mapcat hidden current)
            (map shown current))))

(fn entry-candidate [{:window win : tab}]
  (let [app (win:application)
        app-name (or (and app (app:name)) "")
        title (if tab tab.title (win:title))
        flags (.. (if (and tab (not tab.selected?)) " tab" "")
                  (if (win:isMinimized) " [minimized]" "")
                  (if (and app (app:isHidden)) " [hidden]" ""))]
    {:text (if (= title "") app-name title)
     :annotation (.. app-name flags)
     :keywords app-name
     :window win
     : tab}))

(fn candidate [win]
  "The minibuffer candidate for the window WIN."
  (entry-candidate {:window win}))

(fn show-entry [{:window win : tab}]
  (when tab
    (tab.element:performAction :AXPress))
  (show win))

(fn close-tab [element]
  "Close the tab ELEMENT with Safari's close action or AppKit's close button."
  (let [action (find-first #(str.includes? (str.lower-case $1) "close tab")
                           (or (element:actionNames) []))
        button (find-first #(= ($1:attributeValue :AXIdentifier) :_closeButton)
                           (ax-children element))]
    (if action (element:performAction action)
        button (button:performAction :AXPress)
        nil)))

(fn close-entry [{:window win : tab}]
  "Close TAB, or WIN when it isn't a tab; truthy when it could."
  (if tab
      (let [(ok? closed) (pcall close-tab tab.element)]
        (and ok? closed))
      (win:close)))

(fn read-entry [prompt entries reopen]
  "Read one of ENTRIES with PROMPT and show it; s-w closes the selected one and
  calls REOPEN."
  (minibuffer.completing-read prompt (map entry-candidate entries)
                              {:on-accept (fn [c]
                                            (when c (show-entry c)))
                               :actions {:s-w (fn [c]
                                                (when c
                                                  (if (close-entry c)
                                                      ;; Give the filter a moment to drop it.
                                                      (hs.timer.doAfter 0.2
                                                                        reopen)
                                                      (minibuffer.message (.. "Can't close "
                                                                              c.text)))))}}))

(fn windows-current-last []
  (let [current (hs.window.focusedWindow)]
    (values (cond-> (remove #(same? $1 current) (windows)) current
                    (conj current)) current)))

(fn switch-to-buffer []
  "Read a buffer in the minibuffer, like switch-to-buffer: a tab, or a window
  without tabs. The buffer each window shows comes first, most recent first,
  then the tabs behind them, the current window's last. s-w kills the selected
  buffer: it closes the tab, or the window."
  (let [(wins current) (windows-current-last)
        entries (buffer-entries (map #{:window $1
                                       :tabs (window-tabs $1)
                                       :current? (same? $1 current)}
                                     wins))]
    (if (empty? entries)
        (minibuffer.message "No buffers")
        (read-entry "Switch to buffer: " entries switch-to-buffer))
    nil))

(fn switch-to-window []
  "Read a window in the minibuffer and select it, whatever tab it shows: most
  recent first, the current window last. s-w closes the selected window."
  (let [wins (windows-current-last)]
    (if (empty? wins)
        (minibuffer.message "No windows")
        (read-entry "Switch to window: " (map #{:window $1} wins)
                    switch-to-window))
    nil))

(fn app-windows [app]
  "The standard, unminimized windows of APP in a stable order."
  (->> (app:allWindows)
       (filter (fn [w]
                 (and (w:isStandard) (not (w:isMinimized)))))
       (sort-by (fn [w] (w:id)))))

(fn cycle [step]
  "Focus the next (STEP 1) or previous (STEP -1) window of the frontmost app,
  like next-buffer / previous-buffer."
  (let [app (hs.application.frontmostApplication)
        wins (if app (app-windows app) [])
        current (hs.window.focusedWindow)
        n (count wins)
        index (index-of #(same? $1 current) wins)]
    (if (< n 2)
        (minibuffer.message (.. "No other " (if app (app:name) "") " window"))
        (let [target (nth wins (% (+ (or index 0) step) n))]
          (target:focus)))))

(fn next-window [] (cycle 1))
(fn previous-window [] (cycle -1))

(fn cycle-buffer [step]
  "Show the next (STEP 1) or previous (STEP -1) tab of the focused window, like
  next-buffer / previous-buffer; a window without tabs cycles the app's
  windows instead."
  (let [tabs (-?> (hs.window.focusedWindow) window-tabs)
        n (count (or tabs []))]
    (if (< n 2)
        (cycle step)
        (let [index (or (index-of #$1.selected? tabs) 0)
              tab (nth tabs (% (+ index step) n))]
          (tab.element:performAction :AXPress)))
    nil))

(fn next-buffer [] (cycle-buffer 1))
(fn previous-buffer [] (cycle-buffer -1))

(fn last-window []
  "Switch to the previously focused window, like evil-switch-to-windows-last-buffer."
  (let [current (hs.window.focusedWindow)]
    (if-let [target (find-first #(not (same? $1 current)) (windows))]
            (show target) (minibuffer.message "No other window"))))

(fn frontmost []
  (if-let [app (hs.application.frontmostApplication)] app
          (do
            (minibuffer.message "No frontmost app")
            nil)))

(fn focused-entry [win]
  "The buffer WIN shows: its selected tab, or WIN itself."
  {:window win :tab (find-first #$1.selected? (window-tabs win))})

(fn kill-current-buffer []
  "Kill the focused buffer, like kill-current-buffer: close the tab the
  focused window shows, or the window when it has no tabs. The app may still
  ask to save."
  (if-let [win (hs.window.focusedWindow)]
          (when (not (close-entry (focused-entry win)))
            (minibuffer.message (.. "Can't close " (win:title))))
          (minibuffer.message "No buffer"))
  nil)

(local reload-paths [[:View "Reload Page"]
                     [:View "Reload This Page"]
                     [:View :Reload]])

(fn enabled-menu-path [app paths]
  (find-first #(?. (app:findMenuItem $1) :enabled) paths))

(fn menu-children [app path]
  "The items of the menu at PATH in APP's menu bar, as getMenuItems gives them."
  (or (reduce (fn [items title]
                (?. (find-first #(= $1.AXTitle title) (or items []))
                    :AXChildren 1)) (app:getMenuItems) path) []))

(fn revert-path [app]
  "The menu path that reverts APP's document to its last save: Revert to Saved,
  or Revert To's Last Saved or, failing that, Last Opened item, whose titles
  carry a date."
  (or (enabled-menu-path app
                         [[:File "Revert to Saved"] [:File "Revert To Saved"]])
      (let [items (filter #$1.AXEnabled (menu-children app [:File "Revert To"]))
            starting (fn [prefix]
                       (find-first #(str.starts-with? (or $1.AXTitle "") prefix)
                                   items))]
        (when-let [item (or (starting "Last Saved") (starting "Last Opened"))]
                  [:File "Revert To" item.AXTitle]))))

(fn revert-buffer []
  "Revert the focused buffer from its source, like revert-buffer: a document
  to its last save, which the app confirms, and a page by reloading it."
  (when-let [app (frontmost)]
            (let [win (hs.window.focusedWindow)
                  title (let [t (-?> win (: :title))]
                          (if (or (not t) (= t "")) (app:name) t))]
              (if-let [path
                       (or (revert-path app)
                           (enabled-menu-path app reload-paths))]
                      (app:selectMenuItem path)
                      (minibuffer.message (if (modeline.window-flag win)
                                              (.. title
                                                  " has no changes to revert")
                                              (.. "Can't revert " title))))))
  nil)

(fn regular? [app]
  (and app (= (app:kind) 1)))

(fn apps []
  "Running apps with a Dock icon, most recently focused first (by their
  windows), then the ones without windows."
  (let [seen {}]
    (->> (concat (map (fn [w] (w:application)) (windows))
                 (hs.application.runningApplications))
         (filter (fn [app]
                   (when (and (regular? app) (not (. seen (app:pid))))
                     (tset seen (app:pid) true)
                     true))))))

(fn same-app? [a b]
  (and a b (= (a:pid) (b:pid))))

(fn show-app [app]
  "Bring APP forward like a buffer: unhide it, and unminimize a window when
  none is visible."
  (when (app:isHidden) (app:unhide))
  (when (empty? (app:visibleWindows))
    (when-let [w (find-first #($:isMinimized) (app:allWindows))] (w:unminimize)))
  (app:activate))

(fn app-candidate [app mark?]
  (let [n (count (app-windows app))
        main (app:mainWindow)
        title (or (and main (main:title)) "")]
    {:text (.. (if mark? "* " "") (app:name))
     :annotation (.. (if (= n 1) "1 window" (.. n " windows"))
                     (if (app:isHidden) " [hidden]" "")
                     (if (= title "") "" (.. "  " title)))
     :keywords (or (app:bundleID) "")
     : app}))

(fn others-first [all current same?]
  "ALL with CURRENT moved to the end, like switch-to-buffer's list."
  (cond-> (remove #(same? $1 current) all) (some #(same? $1 current) all)
          (conj current)))

(fn switch-to-app []
  "Read an app in the minibuffer, like switch-to-buffer: most recent first,
  the frontmost last. s-q quits the selected app and reopens the list."
  (let [listed (others-first (apps) (hs.application.frontmostApplication)
                             same-app?)]
    (minibuffer.completing-read "Switch to app: " (map app-candidate listed)
                                {:on-accept (fn [c] (when c (show-app c.app)))
                                 :actions {:s-q (fn [c]
                                                  (when c
                                                    (c.app:kill)
                                                    (hs.timer.doAfter 0.5
                                                                      switch-to-app)))}})))

(fn last-app []
  "Switch to the previously used app, like evil-switch-to-windows-last-buffer."
  (let [current (hs.application.frontmostApplication)]
    (if-let [target (find-first #(not (same-app? $1 current)) (apps))]
            (show-app target) (minibuffer.message "No other app"))))

(fn bury-app []
  "Hide the frontmost app (Cmd-H), like bury-buffer."
  (when-let [app (frontmost)] (app:hide)))

(fn new-window []
  "A new window of the frontmost app (Cmd-N), like clone-indirect-buffer."
  (hs.eventtap.keyStroke [:cmd] :n))

;; pid -> true for the apps marked in `list-apps`.
(local marks (atom {}))

(fn marked? [app]
  (. (deref marks) (app:pid)))

(fn clear-marks []
  (reset! marks {}))

(fn list-apps []
  "An ibuffer-like list of the running apps. s-m marks or unmarks the
  selected app, s-u unmarks all; s-d quits, s-D force quits and s-h hides the
  marked apps (or the selected one), then the list comes back. RET switches."
  (let [listed (apps)
        candidates (map #(app-candidate $1 (marked? $1)) listed)
        selected #(let [s (. (minibuffer.current) :session)]
                    (and s (. s.matches s.selected)))
        targets (fn [c]
                  (let [marked (filter marked? listed)]
                    (if (seq marked) marked
                        c [c.app]
                        [])))
        run-on (fn [verb f]
                 (fn [c]
                   (let [ts (targets c)
                         n (count ts)]
                     (doseq [app ts] (f app))
                     (clear-marks)
                     (when (> n 0)
                       (minibuffer.message (.. verb " " n
                                               (if (= n 1) " app" " apps"))))
                     (hs.timer.doAfter 0.6 list-apps))))]
    (minibuffer.completing-read "Apps: " candidates
                                {:on-accept (fn [c] (clear-marks)
                                              (when c (show-app c.app)))
                                 :on-cancel #(clear-marks)
                                 ;; The candidates are renamed in place: the minibuffer holds them.
                                 :keys {:s-m #(let [c (selected)]
                                                (when c
                                                  (let [pid (c.app:pid)
                                                        mark? (not (. (deref marks)
                                                                      pid))]
                                                    (if mark?
                                                        (swap! marks assoc pid
                                                               true)
                                                        (swap! marks dissoc pid))
                                                    (set c.text
                                                         (.. (if mark? "* "
                                                                 "")
                                                             (c.app:name)))))
                                                true)
                                        :s-u #(do
                                                (clear-marks)
                                                (doseq [c candidates]
                                                       (set c.text (c.app:name)))
                                                true)}
                                 :actions {:s-d (run-on :Quit #($:kill))
                                           :s-D (run-on "Force quit" #($:kill9))
                                           :s-h (run-on :Hid #($:hide))}})))

(fn quit-app []
  "Quit the frontmost app the way Cmd-Q does, so it may still ask to save,
  like kill-buffer."
  (when-let [app (frontmost)]
            (minibuffer.y-or-n-p (.. "Quit " (app:name) "?") #(app:kill))))

(fn force-quit-app []
  "Terminate the frontmost app without letting it save, like Force Quit."
  (when-let [app (frontmost)]
            (minibuffer.y-or-n-p (.. "Force quit " (app:name)
                                     "? Unsaved changes are lost.")
                                 #(app:kill9))))

(fn relaunch [app]
  "Quit APP and open it again once it has exited, like revert-buffer.
  Hammerspoon itself relaunches."
  (let [name (app:name)
        bundle (app:bundleID)]
    (if (= bundle hs.processInfo.bundleID) (hs.relaunch) (not bundle)
        (minibuffer.message (.. "Can't relaunch " name))
        (let [waited (atom 0)
              stop #(: (deref relaunch-timer) :stop)]
          (app:kill)
          (when (deref relaunch-timer) (stop))
          (reset! relaunch-timer
                  (hs.timer.doEvery 0.25
                                    (fn []
                                      (swap! waited #(+ $1 0.25))
                                      (if (app:isRunning)
                                          (when (>= (deref waited)
                                                    relaunch-timeout)
                                            (stop)
                                            (minibuffer.message (.. name
                                                                    " didn't quit")))
                                          (do
                                            (stop)
                                            (hs.application.launchOrFocusByBundleID bundle))))))
          nil))))

(fn relaunch-app []
  "Quit the frontmost app and open it again once it has exited, after
  confirmation."
  (when-let [app (frontmost)]
            (minibuffer.y-or-n-p (.. "Relaunch " (app:name) "?")
                                 #(relaunch app))))

{: init
 : show
 : buffer-entries
 : window-tabs
 : windows
 : candidate
 : switch-to-buffer
 : switch-to-window
 : next-buffer
 : kill-current-buffer
 : revert-buffer
 : previous-buffer
 : next-window
 : previous-window
 : last-window
 : apps
 : show-app
 : switch-to-app
 : last-app
 : bury-app
 : new-window
 : list-apps
 : quit-app
 : force-quit-app
 : relaunch
 : relaunch-app}
