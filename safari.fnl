"
Safari commands for safari-mode. Menu paths verified on Safari 27.2.

Most commands select a menu item. A list of titles names the states of an item
that Safari renames when toggled (Show Sidebar/Hide Sidebar), so those commands
toggle, as do checkbox items such as Always Show Toolbar in Full Screen.
"

(require-macros :lib.clojure)
(local {: reduce : assoc! : atom : deref : reset! : swap! : inc : some}
       (require :lib.core))

(local str (require :lib.string))

(local {: menu-item : notify} (require :lib.modes))

(local close-tab (menu-item [:File "Close Tab"]))
(local close-window (menu-item [:File "Close Window"]))

(fn close-tab-or-window [app]
  "Close the current tab like Cmd-W; Safari disables Close Tab on the last tab."
  (if (?. (: app :findMenuItem [:File "Close Tab"]) :enabled)
      (close-tab app)
      (close-window app)))

(fn reader? [app]
  "Whether Reader is showing in APP, Safari: its View menu offers Hide Reader."
  (not= nil (: app :findMenuItem [:View "Hide Reader"])))

(local address-field-id :WEB_BROWSER_ADDRESS_AND_SEARCH_FIELD)

(fn find-element [element pred depth]
  "The first element under ELEMENT, at most DEPTH levels down and outside web
  content, for which PRED holds."
  (if (pred element) element
      (and (> depth 0) (not= (: element :attributeValue :AXRole) :AXWebArea))
      (some #(find-element $1 pred (- depth 1))
            (or (: element :attributeValue :AXChildren) []))))

(fn url [app]
  "The address in the toolbar of APP's, Safari's, focused window, or nil."
  (-?> (hs.axuielement.applicationElement app)
       (: :attributeValue :AXFocusedWindow)
       (find-element #(= (: $1 :attributeValue :AXIdentifier) address-field-id)
                     6)
       (: :attributeValue :AXValue)))

(fn host [address]
  "The lowercased host of ADDRESS, with or without a scheme."
  (-?> (or (string.match address "^%a[%w+.-]*://([^/?#]+)")
           (string.match address "^([^/?#%s]+)"))
       (string.gsub ":%d+$" "")
       (string.lower)))

(local reset-script "for p in $(/usr/bin/pgrep -f WebKit.Networking.xpc); do
  /usr/sbin/lsof -a -p $p -Fn 2>/dev/null |
    /usr/bin/grep -q /Library/Containers/com.apple.Safari/ && kill -KILL $p
done")

(fn reset-connections [callback]
  "Kill Safari's WebKit networking process, told apart from other apps' by its
  open files in Safari's container (it ignores SIGTERM), then call CALLBACK.
  WebKit starts a new one at once, dropping connections such as those opened
  before a VPN came up, which would otherwise keep going around it. Downloads
  and streams in other tabs are interrupted."
  (: (hs.task.new :/bin/sh (fn [_ _ _] (hs.timer.doAfter 1 callback) nil)
                  [:-c reset-script]) :start)
  nil)

(fn on-site? [domain]
  "An :on? predicate for a minor mode: whether Safari's focused window shows
  DOMAIN or one of its subdomains."
  (fn [app]
    (let [h (-?> (url app) (host))]
      (or (= h domain) (and (not= nil h) (str.ends-with? h (.. "." domain)))))))

(local tab-bar-path [:View "Always Show Tab Bar"])

(fn wait-for [get on-found on-timeout]
  "Call ON-FOUND with (GET)'s value once it is truthy, polling for up to 2 s."
  (let [tries (atom 0)
        timer (atom nil)]
    (reset! timer
            (hs.timer.doEvery 0.05
                              (fn []
                                (swap! tries inc)
                                (let [value (get)]
                                  (when (or value (> (deref tries) 40))
                                    (: (deref timer) :stop)
                                    (if value (on-found value) (on-timeout)))))))))

(fn tab-bar-toggled [was-on?]
  (notify (.. "Always Show Tab Bar " (if was-on? :off :on))))

(fn toggle-tab-bar [app]
  "Toggle View › Always Show Tab Bar. Safari disables it while the window has
  more than one tab, as the tab bar shows then anyway; the setting is Safari's,
  not the window's, so toggle it from a new one-tab window, closed right after."
  (let [item (: app :findMenuItem tab-bar-path)
        original (: app :focusedWindow)]
    (if (not item) (notify "Menu item not found: View → Always Show Tab Bar")
        item.enabled (do
                      (: app :selectMenuItem tab-bar-path)
                      (tab-bar-toggled item.ticked))
        (do
          (: app :selectMenuItem [:File "New Window"])
          (wait-for #(let [w (: app :focusedWindow)]
                       (and w
                            (or (not original)
                                (not= (: w :id) (: original :id)))
                            w))
                    (fn [window]
                      (fn done [toggled-from]
                        (: window :close)
                        (when original (: original :focus))
                        (if (= toggled-from nil)
                            ;; The Compact and Vertical tab layouts have no tab bar.
                            (notify "Always Show Tab Bar needs View → Tab Layout → Separate")
                            (tab-bar-toggled toggled-from)))

                      ;; Safari enables the item a moment after the window shows.
                      (wait-for #(let [item (: app :findMenuItem tab-bar-path)]
                                   (when (?. item :enabled) item))
                                (fn [item]
                                  (: app :selectMenuItem tab-bar-path)
                                  (done item.ticked))
                                #(done nil)))
                    #(notify "Unavailable now: View → Always Show Tab Bar"))))))

;; Safari shows a speaker in the address field while the tab plays audio. Its
;; context menu, which AXShowMenu doesn't open, has Enter (or Exit) Picture in
;; Picture; the menu then shows in the toolbar's accessibility tree.
(local audio-indicator-id :UnifiedField._audioIndicator)

(fn focused-window-element [app]
  (-?> (hs.axuielement.applicationElement app)
       (: :attributeValue :AXFocusedWindow)))

(fn audio-indicator [app]
  "The speaker Safari shows in the address field while the tab plays audio,
  or nil."
  (-?> (focused-window-element app)
       (find-element #(= (: $1 :attributeValue :AXIdentifier)
                         audio-indicator-id) 8)))

(fn playing? [app]
  "Whether the current tab of APP's, Safari's, focused window plays audio."
  (not= nil (audio-indicator app)))

(fn pip-item [app]
  (-?> (focused-window-element app)
       (find-element #(and (= (: $1 :attributeValue :AXRole) :AXMenuItem)
                           (-?> (: $1 :attributeValue :AXTitle)
                                (str.ends-with? "Picture in Picture")))
                     6)))

(fn right-click [element]
  "Right-click the middle of ELEMENT, leaving the pointer where it was."
  (let [{: x : y : w : h} (: element :attributeValue :AXFrame)
        at {:x (+ x (/ w 2)) :y (+ y (/ h 2))}
        pointer (hs.mouse.absolutePosition)
        {: newMouseEvent : types} hs.eventtap.event]
    (: (newMouseEvent types.rightMouseDown at) :post)
    (: (newMouseEvent types.rightMouseUp at) :post)
    (hs.mouse.absolutePosition pointer)))

(fn pip-restore-button []
  "The Restore button of the Picture in Picture window, if one is open."
  (-?> (hs.application.get :com.apple.PIPAgent)
       (hs.axuielement.applicationElement)
       (find-element #(= (: $1 :attributeValue :AXIdentifier) :restore) 3)))

(fn picture-in-picture [app]
  "Move the video playing in the current tab into Picture in Picture, or back.
  Safari offers it in the context menu of the address field's speaker, which
  shows while the tab plays audio, so a muted video works but a silent one
  doesn't. The speaker goes away while the video is in Picture in Picture, so
  that window's Restore button brings it back."
  (if-let [restore (pip-restore-button)]
          (do
            (: restore :performAction :AXPress)
            (notify "Exit Picture in Picture"))
          (if-let [indicator (audio-indicator app)]
                  (do
                    (right-click indicator)
                    (wait-for #(pip-item app)
                              (fn [item]
                                (notify (: item :attributeValue :AXTitle))
                                (: item :performAction :AXPress))
                              #(do
                                 (-?> (focused-window-element app)
                                      (find-element #(= (: $1 :attributeValue
                                                           :AXRole)
                                                        :AXMenu)
                                                    6)
                                      (: :performAction :AXCancel))
                                 (notify "Picture in Picture isn't offered for this tab"))))
                  (notify "No video is playing in this tab")))
  nil)

(local menu-commands [;; General
                      [:safari.focus-address
                       "Focus address/search field"
                       [:File "Open Location…"]]
                      [:safari.find "Find in page" [:Edit :Find "Find…"]]
                      [:safari.back :Back [:History :Back]]
                      [:safari.forward :Forward [:History :Forward]]
                      ;; Tabs
                      [:safari.tab.new "New tab" [:File "New Tab"]]
                      [:safari.tab.new-at-end
                       "New tab at end"
                       [:File "New Tab at End"]]
                      [:safari.tab.close-others
                       "Close other tabs"
                       [:File "Close Other Tabs"]]
                      [:safari.tab.duplicate
                       "Duplicate tab"
                       [:Window "Duplicate Tab"]]
                      [:safari.tab.pin
                       "Pin/unpin tab"
                       [:Window ["Pin Tab" "Unpin Tab"]]]
                      [:safari.tab.mute
                       "Mute/unmute tab"
                       [:Window ["Mute This Tab" "Unmute This Tab"]]]
                      [:safari.tab.move-to-window
                       "Move tab to new window"
                       [:Window "Move Tab to New Window"]]
                      [:safari.tab.previous
                       "Previous tab"
                       [:Window "Show Previous Tab"]]
                      [:safari.tab.next "Next tab" [:Window "Show Next Tab"]]
                      [:safari.tab.overview
                       "Show/hide tab overview"
                       [:View ["Show Tab Overview" "Hide Tab Overview"]]]
                      [:safari.tab.arrange.title
                       "Arrange tabs by title"
                       [:Window "Arrange Tabs By" :Title]]
                      [:safari.tab.arrange.website
                       "Arrange tabs by website"
                       [:Window "Arrange Tabs By" :Website]]
                      ;; Windows
                      [:safari.window.new "New window" [:File "New Window"]]
                      [:safari.window.new-private
                       "New private window"
                       [:File "New Private Window"]]
                      [:safari.window.close
                       "Close window"
                       [:File "Close Window"]]
                      [:safari.window.minimize :Minimize [:Window :Minimize]]
                      [:safari.window.zoom :Zoom [:Window :Zoom]]
                      [:safari.window.fill :Fill [:Window :Fill]]
                      [:safari.window.center :Center [:Window :Center]]
                      [:safari.window.merge
                       "Merge all windows"
                       [:Window "Merge All Windows"]]
                      [:safari.window.full-screen
                       "Enter/exit full screen"
                       [:View ["Enter Full Screen" "Exit Full Screen"]]]
                      ;; Toolbar and bars
                      [:safari.toolbar.show
                       "Always Show Toolbar in Full Screen"
                       [:View "Always Show Toolbar in Full Screen"]]
                      [:safari.toolbar.customize
                       "Customize Toolbar…"
                       [:View "Customize Toolbar…"]]
                      [:safari.toolbar.favorites-bar
                       "Show/hide favorites bar"
                       [:View ["Show Favorites Bar" "Hide Favorites Bar"]]]
                      [:safari.toolbar.status-bar
                       "Show/hide status bar"
                       [:View ["Show Status Bar" "Hide Status Bar"]]]
                      ;; Sidebar
                      [:safari.sidebar.toggle
                       "Show/hide sidebar"
                       [:View ["Show Sidebar" "Hide Sidebar"]]]
                      [:safari.sidebar.bookmarks
                       "Bookmarks sidebar"
                       [:View
                        ["Show Bookmarks Sidebar" "Hide Bookmarks Sidebar"]]]
                      [:safari.sidebar.reading-list
                       "Reading list sidebar"
                       [:View
                        ["Show Reading List Sidebar"
                         "Hide Reading List Sidebar"]]]
                      [:safari.sidebar.shared
                       "Shared with You"
                       [:View ["Show Shared with You" "Hide Shared with You"]]]
                      ;; Page view
                      [:safari.view.reader
                       "Show/hide Reader"
                       [:View ["Show Reader" "Hide Reader"]]]
                      [:safari.view.downloads
                       "Show downloads"
                       [:View "Show Downloads"]]
                      [:safari.zoom.in "Zoom in" [:View "Zoom In"]]
                      [:safari.zoom.out "Zoom out" [:View "Zoom Out"]]
                      [:safari.zoom.reset "Actual size" [:View "Actual Size"]]
                      [:safari.zoom.text-bigger
                       "Make text bigger"
                       [:View "Make Text Bigger"]]
                      [:safari.zoom.text-smaller
                       "Make text smaller"
                       [:View "Make Text Smaller"]]
                      ;; Reload
                      [:safari.reload.page "Reload page" [:View "Reload Page"]]
                      [:safari.reload.from-origin
                       "Reload page from origin"
                       [:View "Reload Page From Origin"]]
                      [:safari.reload.content-blockers
                       "Reload without/with content blockers"
                       [:View
                        ["Reload Without Content Blockers"
                         "Reload With Content Blockers"]]]
                      [:safari.reload.stop "Stop loading" [:View :Stop]]
                      ;; History
                      [:safari.history.show
                       "Show/hide history"
                       [:History ["Show All History" "Hide History"]]]
                      [:safari.history.home :Home [:History :Home]]
                      [:safari.history.search-results
                       "Return to search results"
                       [:History "Return to Search Results"]]
                      [:safari.history.reopen
                       "Reopen last closed tab/window"
                       [:History
                        ["Reopen Last Closed Tab" "Reopen Last Closed Window"]]]
                      [:safari.history.reopen-session
                       "Reopen all windows from last session"
                       [:History "Reopen All Windows from Last Session"]]
                      [:safari.history.clear
                       "Clear history…"
                       [:History "Clear History…"]]
                      ;; Bookmarks
                      [:safari.bookmark.add
                       "Add bookmark…"
                       [:Bookmarks "Add Bookmark…"]]
                      [:safari.bookmark.reading-list
                       "Add to reading list"
                       [:Bookmarks "Add to Reading List"]]
                      [:safari.bookmark.edit
                       "Edit bookmarks"
                       [:Bookmarks "Edit Bookmarks"]]
                      [:safari.bookmark.show
                       "Show/hide bookmarks"
                       [:Bookmarks ["Show Bookmarks" "Hide Bookmarks"]]]
                      [:safari.bookmark.start-page
                       "Show start page"
                       [:Bookmarks "Show Start Page"]]
                      ;; Develop (Settings → Advanced → Show features for web developers)
                      [:safari.develop.inspector
                       "Web inspector"
                       [:Develop ["Show Web Inspector" "Close Web Inspector"]]]
                      [:safari.develop.console
                       "Show JavaScript console"
                       [:Develop "Show JavaScript Console"]]
                      [:safari.develop.source
                       "Show page source"
                       [:Develop "Show Page Source"]]
                      [:safari.develop.element
                       "Start element selection"
                       [:Develop "Start Element Selection"]]
                      [:safari.develop.responsive
                       "Responsive design mode"
                       [:Develop
                        ["Enter Responsive Design Mode"
                         "Exit Responsive Design Mode"]]]
                      [:safari.develop.empty-caches
                       "Empty caches"
                       [:Develop "Empty Caches"]]])

(local commands (reduce (fn [cmds [id title path]]
                          (assoc! cmds id {: title :fn (menu-item path)}))
                        {:safari.tab.close {:title "Close tab (window if last tab)"
                                            :fn close-tab-or-window}
                         :safari.toolbar.tab-bar {:title "Always Show Tab Bar"
                                                  :fn toggle-tab-bar}
                         :safari.view.picture-in-picture {:title "Picture in Picture"
                                                          :fn picture-in-picture}}
                        menu-commands))

{: commands
 : reader?
 : playing?
 : picture-in-picture
 : url
 : host
 : on-site?
 : reset-connections}
