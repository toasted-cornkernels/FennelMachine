"A small, Emacs-inspired status line for the frontmost application."

(local {: atom
        : deref
        : reset!
        : swap!
        : assoc
        : concat
        : map
        : find-first
        : some} (require :lib.core))

(local theme (require :lib.theme))
(local palette theme.palette)
(local str (require :lib.string))
(local {: release} (require :lib.canvas))

(local height 35)
(local frame-border 15)
(local fringe-width 8)
(local mode-line-width 6)
(local pad-x (+ frame-border fringe-width mode-line-width))
(local font-size 18)
(local system-refresh-seconds 15)
(local global-refresh-seconds 5)
(local ssid-chars 8)
(local font-names (hs.styledtext.fontNames))
(local font-name (let [preferred :D2CodingLigatureNF
                       fallback :Menlo-Regular]
                   (if (hs.fnutils.contains font-names preferred) preferred
                       fallback)))

(local bold-font-name (let [bold (.. font-name :-Bold)]
                        (if (hs.fnutils.contains font-names bold) bold
                            font-name)))

(local text-y (let [size (hs.drawing.getTextDrawingSize :M
                                                        {:font font-name
                                                         :size font-size})]
                (math.floor (/ (- height size.h) 2))))

(local state (atom {:enabled false
                    :visible false
                    :canvas nil
                    :timer nil
                    :system-timer nil
                    :watcher nil
                    :bluetooth-task nil
                    :frame nil
                    :system nil
                    :system-at 0
                    :minor nil
                    :buffer nil
                    :globals nil
                    :last nil}))

(local blueutil-path
       (find-first #(hs.fs.attributes $1)
                   [:/opt/homebrew/bin/blueutil :/usr/local/bin/blueutil]))

(fn buffer-flag [actions-title]
  "Emacs' modified flag for a document window from the title of its document
  actions button, ACTIONS-TITLE: ** with unsaved changes (macOS shows Edited),
  %% when locked, -- when saved, and nil for a window that isn't a document."
  (if (= actions-title nil) nil
      (= actions-title "") "--"
      (= actions-title :Locked) "%%"
      "**"))

(fn line-data [app-name
               window-title
               mode-title
               time
               system
               ?minor-titles
               ?flag]
  "Build status segments for the frontmost application. The mode segment lists
  the major mode, then ?MINOR-TITLES, as Emacs' mode line does; ?FLAG, from
  `buffer-flag`, comes before the title."
  (let [window-title (and window-title (not= window-title "") window-title)]
    {:app (or app-name :Desktop)
     :title (if (and ?flag window-title) (.. ?flag " " window-title)
                window-title)
     :mode (str.join " "
                     (concat [(or mode-title :Global)] (or ?minor-titles [])))
     : time
     : system}))

(fn truncate [text max-chars]
  (let [char-count (or (utf8.len text) (length text))]
    (if (<= char-count max-chars) text
        (<= max-chars 1) ""
        (.. (text:sub 1 (- (utf8.offset text max-chars) 1)) "…"))))

(fn update-system []
  "Refresh inexpensive local status and launch Bluetooth polling asynchronously."
  (let [wifi (hs.wifi.currentNetwork)
        wifi-info (hs.wifi.interfaceDetails)
        percentage (hs.battery.percentage)
        power-source (hs.battery.powerSource)
        charging? (hs.battery.isCharging)
        previous (deref state)
        wifi-label (if wifi
                       (.. "WiFi:" (truncate wifi ssid-chars))
                       (if (and wifi-info wifi-info.active) "WiFi:on"
                           "WiFi:off"))
        battery-label (if (and percentage (>= percentage 0))
                          (.. "Bat:" (math.floor percentage) "%"
                              (if charging? "+"
                                  (= power-source "AC Power") " AC"
                                  ""))
                          "Bat:?")
        system {:wifi wifi-label
                :bluetooth (or (?. previous :system :bluetooth) "BT:…")
                :battery battery-label}
        now (os.time)]
    (reset! state (assoc previous :system system :system-at now))
    (when (and blueutil-path (not previous.bluetooth-task))
      (let [task (hs.task.new blueutil-path
                              (fn [code output _stderr]
                                (let [current (deref state)
                                      power (and (= code 0) output
                                                 (output:match "^%s*(%d+)%s*$"))
                                      label (if (= power :1) "BT:on"
                                                (= power :0) "BT:off"
                                                "BT:?")]
                                  (reset! state
                                          (assoc current :bluetooth-task nil
                                                 :system
                                                 (assoc current.system
                                                        :bluetooth label)))
                                  true))
                              [:--power])]
        (reset! state (assoc (deref state) :bluetooth-task task))
        (task:start)))))

(fn refresh-system []
  (let [current (deref state)]
    (or current.system {:wifi "WiFi:…"
                        :bluetooth "BT:…"
                        :battery "Bat:…"})))

;; lib.modes requires which-key, which requires this, so it's required late.
(fn mode-of [app]
  ((. (require :lib.modes) :mode-for-app) app))

(fn mode-title [app]
  (let [mode (mode-of app)]
    (and mode (or mode.title mode.id))))

(fn minor-mode-titles [app mode]
  "Titles of MODE's minor modes, inherited ones included, that are on in APP."
  (if mode
      (map #$1.title ((. (require :lib.modes) :active-minor-modes) app mode))
      []))

(fn current-minor-titles [app]
  "The cached minor modes, when they were read from APP, then the cached
  global ones."
  (let [{: minor : globals} (deref state)]
    (concat (or (and app minor (= minor.pid (app:pid)) minor.titles) [])
            (or (?. globals :titles) []))))

(fn document-actions-title [window]
  "The title of WINDOW's document actions button, the title bar's menu button
  that document windows have: Edited, Locked or empty; nil without one."
  (let [element (and window (hs.axuielement.windowElement window))]
    (-?> element
         (: :attributeValue :AXChildren)
         (->> (some #(when (= (: $1 :attributeValue :AXRole) :AXMenuButton)
                       (or (: $1 :attributeValue :AXTitle) "")))))))

(fn window-flag [window]
  "WINDOW's modified flag, as `buffer-flag` gives it; nil when it isn't a
  document or can't be read."
  (let [(ok? actions-title) (pcall document-actions-title window)]
    (and ok? (buffer-flag actions-title))))

(fn current-flag [window]
  "The cached modified flag, when it was read from WINDOW."
  (let [{: buffer} (deref state)]
    (when (and window buffer (= buffer.id (window:id)))
      buffer.flag)))

(fn frame-above [frame]
  "Return the full-width, Emacs-height mode-line frame above FRAME."
  {:x frame.x :y (- frame.y height) :w frame.w :h height})

(fn same-frame? [a b]
  (and a b (= a.x b.x) (= a.y b.y) (= a.w b.w) (= a.h b.h)))

(fn styled [text color alignment bold?]
  (hs.styledtext.new text
                     {:font {:name (if bold? bold-font-name font-name)
                             :size font-size}
                      :color {:hex color}
                      :paragraphStyle {: alignment :lineBreak :truncateTail}}))

(fn render []
  (let [previous (deref state)]
    (if (not (and previous.enabled previous.visible previous.frame))
        nil
        (let [app (hs.application.frontmostApplication)
              window (hs.window.focusedWindow)
              frame previous.frame
              mode (mode-title app)
              now (os.time)
              system (refresh-system)
              data (line-data (and app (app:name)) (and window (window:title))
                              mode (os.date "%H:%M") system
                              (current-minor-titles app) (current-flag window))
              text-width (- frame.w (* 2 pad-x))
              max-chars (math.max 1
                                  (math.floor (/ text-width (* font-size 0.65))))
              left-chars (math.floor (* max-chars 0.55))
              right-chars (- max-chars left-chars)
              app-chars (math.min (utf8.len data.app)
                                  (math.floor (* left-chars 0.4)))
              app-text (truncate data.app app-chars)
              title-chars (math.max 1 (- left-chars app-chars 2))
              title-text (truncate (or data.title "") title-chars)
              system-text (str.join "  "
                                    [system.wifi
                                     system.bluetooth
                                     system.battery])
              mode-chars (math.max 1 (- right-chars (utf8.len system-text) 9))
              mode-text (truncate data.mode mode-chars)
              left (.. app-text (if (= title-text "") "" (.. "  " title-text)))
              right (str.join "  " [mode-text data.time system-text])
              colors {:bg palette.bg
                      :text palette.mode-line-fg
                      :border palette.border
                      :fg palette.fg
                      :dim palette.dim
                      :key palette.key}
              old-colors (?. previous :last :colors)]
          (when (and frame previous.enabled
                     (or (not= left (?. previous :last :left))
                         (not= right (?. previous :last :right))
                         (not= colors.bg old-colors.bg)
                         (not= colors.text old-colors.text)
                         (not= colors.border old-colors.border)
                         (not= colors.fg old-colors.fg)
                         (not= colors.dim old-colors.dim)
                         (not= colors.key old-colors.key)
                         (not (same-frame? frame (?. previous :last :frame)))))
            (let [canvas (or previous.canvas
                             (doto (hs.canvas.new frame)
                               (: :level hs.canvas.windowLevels.overlay)
                               (: :behavior [:canJoinAllSpaces :stationary])))
                  elements [{:type :rectangle
                             :action :fill
                             :fillColor {:hex palette.bg}}
                            {:type :rectangle
                             :action :fill
                             :fillColor {:hex palette.border}
                             :frame {:x 0 :y 0 :w frame.w :h 1}}
                            {:type :text
                             :text (.. (styled app-text palette.key :left true)
                                       (styled (if (= title-text "") "" "  ")
                                               palette.dim :left)
                                       (styled title-text palette.mode-line-fg
                                               :left))
                             :frame {:x pad-x
                                     :y text-y
                                     :w (* text-width 0.55)
                                     :h (- height text-y)}}
                            {:type :text
                             :text (.. (styled mode-text palette.mode-line-fg
                                               :right)
                                       (styled "  " palette.border :right)
                                       (styled data.time palette.mode-line-fg
                                               :right)
                                       (styled "  " palette.border :right)
                                       (styled system.wifi palette.mode-line-fg
                                               :right)
                                       (styled "  " palette.border :right)
                                       (styled system.bluetooth
                                               palette.mode-line-fg :right)
                                       (styled "  " palette.border :right)
                                       (styled system.battery
                                               palette.mode-line-fg :right))
                             :frame {:x (+ pad-x (* text-width 0.55))
                                     :y text-y
                                     :w (* text-width 0.45)
                                     :h (- height text-y)}}]]
              (doto canvas
                (: :frame frame)
                (: :replaceElements elements)
                (: :show))
              (reset! state
                      (assoc previous :canvas canvas :last
                             {: left : right : colors : frame} :system system
                             :system-at (or previous.system-at now)))))))))

;; Minor modes are read through menus and the modified flag through the
;; window's AX children, which takes milliseconds, so they are refreshed off
;; the keypress path and rendered from the cache.
(fn refresh-minor-modes []
  (when (. (deref state) :visible)
    (let [app (hs.application.frontmostApplication)
          window (hs.window.focusedWindow)
          titles (minor-mode-titles app (mode-of app))]
      (swap! state assoc :minor {:pid (and app (app:pid)) : titles} :buffer
             {:id (and window (window:id)) :flag (window-flag window)})
      (render))))

;; Global minor modes can take tens of milliseconds to read (Do Not Disturb
;; reads the menu bar), so they're refreshed less often.
(fn refresh-global-modes []
  (when (. (deref state) :visible)
    (let [titles (map #$1.title
                      ((. (require :lib.modes) :active-global-minor-modes)))]
      (swap! state assoc :globals {: titles :at (os.time)})
      (render))))

(fn refresh-stale-global-modes []
  (when (< (or (?. (deref state) :globals :at) 0)
           (- (os.time) global-refresh-seconds))
    (refresh-global-modes)))

(fn show [menu-frame]
  "Show the modeline above MENU-FRAME."
  (let [previous (deref state)]
    (when previous.enabled
      (reset! state (assoc previous :visible true :frame
                           (frame-above menu-frame)))
      (when (not previous.visible)
        (when previous.watcher (previous.watcher:start))
        (when previous.timer (previous.timer:start))
        (when previous.system-timer (previous.system-timer:start)))
      (when previous.canvas
        (: previous.canvas :frame (frame-above menu-frame))
        (: previous.canvas :show))
      (render)
      (hs.timer.doAfter 0 refresh-minor-modes)
      (when (not previous.visible)
        (hs.timer.doAfter 0 refresh-stale-global-modes)))
    nil))

(fn hide []
  "Hide the modeline, keeping its idle update services. Its canvas is deleted
  so the next `show` draws on a fresh one, as which-key's panel does."
  (let [previous (deref state)]
    (when previous.visible
      (when previous.timer (previous.timer:stop))
      (when previous.system-timer (previous.system-timer:stop))
      (when previous.watcher (previous.watcher:stop)))
    (release previous.canvas)
    (reset! state (assoc previous :visible false :frame nil :canvas nil :last
                         nil)))
  nil)

(fn dispose []
  (let [{: canvas : timer : system-timer : watcher : bluetooth-task} (deref state)]
    (when timer (timer:stop))
    (when system-timer (system-timer:stop))
    (when watcher (watcher:stop))
    (when bluetooth-task (bluetooth-task:terminate))
    (release canvas)
    (reset! state {:enabled false
                   :visible false
                   :canvas nil
                   :timer nil
                   :system-timer nil
                   :watcher nil
                   :bluetooth-task nil
                   :frame nil
                   :system nil
                   :system-at 0
                   :minor nil
                   :buffer nil
                   :globals nil
                   :last nil})))

(fn init [config]
  "Enable the modeline unless config sets :modeline false; return its cleanup."
  (dispose)
  (let [enabled (not= config.modeline false)]
    (reset! state (assoc (deref state) :enabled enabled))
    (when enabled
      (update-system)
      (let [watcher (hs.application.watcher.new (fn [_name _event _app]
                                                  (render)
                                                  (refresh-minor-modes)))
            timer (hs.timer.new 1 refresh-minor-modes)
            system-timer (hs.timer.new system-refresh-seconds
                                       (fn []
                                         (update-system)
                                         (refresh-global-modes)))]
        (reset! state (assoc (deref state) :watcher watcher :timer timer
                             :system-timer system-timer)))))

  (fn cleanup [] (dispose)))

(fn enabled? []
  "Whether the modeline is enabled in config."
  (. (deref state) :enabled))

{: init
 : show
 : hide
 : enabled?
 : line-data
 : buffer-flag
 : window-flag
 : frame-above}
