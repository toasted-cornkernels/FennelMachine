(require-macros :lib.clojure)
(local {: map
        : map-indexed
        : filter
        : remove
        : keep
        : find-first
        : every?
        : reduce-kv
        : sort-by
        : some
        : compare
        : concat
        : conj
        : pop
        : take-last
        : last
        : nth
        : count
        : seq
        : get
        : get-in
        : merge
        : assoc!
        : update
        : atom
        : deref
        : swap!
        : reset!} (require :lib.core))

(local str (require :lib.string))
(local {: global-filter} (require :lib.utils))
(local minibuffer (require :lib.minibuffer))
(local {: ordered-windows} (require :lib.ordered-windows))
(local canvas (require :hs.canvas))

;; History ==========================================
;; ==================================================

;; Like winner-mode: each step holds the frames some windows had before a
;; change, so commands that move several windows undo in one step.
(local history (atom {:undo [] :redo []}))
(local history-limit 50)

(fn snapshot [wins]
  (keep (fn [w]
          (when (w:id) {:id (w:id) :frame (w:frame)})) wins))

(fn same-step? [a b]
  (and a b (= (count a) (count b))
       (every? (fn [same?] same?) (map (fn [x y]
                                         (and (= x.id y.id) (= x.frame y.frame)))
                                       a b))))

(fn push-history! [?wins]
  "Record the frames of ?WINS (the focused window by default) before a change."
  (let [step (snapshot (or ?wins [(hs.window.focusedWindow)]))]
    (swap! history (fn [{: undo}]
                     {:undo (if (and (seq step)
                                     (not (same-step? step (last undo))))
                                (take-last history-limit (conj undo step))
                                undo)
                      :redo []}))))

(fn restore-step! [from to]
  "Move the last step of the FROM history back into place, recording the frames
  it replaces in the TO history. Returns false when FROM is empty."
  (if-let [step (last (get (deref history) from))]
          (do
            (swap! history update from pop)
            (let [back (keep (fn [e]
                               (when-let [w (hs.window.get e.id)]
                                         (let [frame (w:frame)]
                                           (w:setFrame e.frame)
                                           {:id e.id : frame})))
                             step)]
              (swap! history update to conj back)
              true)) false))

(fn pop-history! []
  "Undo the last window change."
  (if (restore-step! :undo :redo)
      (let [n (count (get (deref history) :undo))]
        (minibuffer.message (.. :Undo (if (< 0 n) (.. " (" n " more)") ""))))
      (minibuffer.message "Nothing to undo")))

(fn unpop-history! []
  "Redo the last undone window change."
  (if (restore-step! :redo :undo)
      (minibuffer.message :Redo)
      (minibuffer.message "Nothing to redo")))

(fn remember-frames [wins]
  "Record the frames of WINS so that the next change to them can be undone."
  (push-history! wins))

(fn undo []
  (pop-history!))

(fn redo []
  (unpop-history!))

;; ;; My Addition!! ====================================
;; ==================================================

;; Each adjustment takes the focused window's frame and its screen's
;; usable frame (excluding menu bar and Dock) and returns the target frame.

(fn bar-settings []
  "Whether the menu bar and the Dock hide, and the Dock's side. Asked of
  cfprefsd through defaults: the plist files lag behind."
  (let [(out) (hs.execute (.. "/usr/bin/defaults read -g _HIHideMenuBar 2>/dev/null; echo ';'; "
                              "/usr/bin/defaults read com.apple.dock autohide 2>/dev/null; echo ';'; "
                              "/usr/bin/defaults read com.apple.dock orientation 2>/dev/null"))
        [menu dock side] (map str.trim (str.re-seq "([^;]*);" (.. out ";")))]
    {:menu-hidden? (= menu :1)
     :dock-hidden? (= dock :1)
     :dock-side (if (or (= side nil) (= side "")) :bottom side)}))

(fn menu-bar-height []
  (or (-?> (hs.application.frontmostApplication)
           (hs.axuielement.applicationElement)
           (. :AXMenuBar)
           (. :AXFrame)
           (. :h)) 30))

(fn usable-frame [screen]
  "SCREEN's frame minus the menu bar and the Dock where they aren't hidden.
  Hammerspoon's screen:frame() can keep the insets of a menu bar or Dock that
  has since been set to hide (or shown again), so go by the settings."
  (let [full (screen:fullFrame)
        cached (screen:frame)
        {: menu-hidden? : dock-hidden? :dock-side side} (bar-settings)
        top (if menu-hidden? full.y
                (> cached.y full.y) cached.y
                (+ full.y (menu-bar-height)))
        left (if (and dock-hidden? (= side :left)) full.x cached.x)
        right (if (and dock-hidden? (= side :right))
                  (+ full.x full.w)
                  (+ cached.x cached.w))
        bottom (if (and dock-hidden? (= side :bottom))
                   (+ full.y full.h)
                   (+ cached.y cached.h))]
    (hs.geometry.rect left top (- right left) (- bottom top))))

(fn nudge [dx dy dw dh]
  (fn [window-frame]
    (set window-frame.x (+ window-frame.x dx))
    (set window-frame.y (+ window-frame.y dy))
    (set window-frame.w (+ window-frame.w dw))
    (set window-frame.h (+ window-frame.h dh))
    window-frame))

(fn center-enlarge [rate]
  (fn [window-frame screen-frame]
    (set window-frame.x (+ screen-frame.x (* screen-frame.w (- 1 rate) 0.5)))
    (set window-frame.y (+ screen-frame.y (* screen-frame.h (- 1 rate) 0.5)))
    (set window-frame.w (* screen-frame.w rate))
    (set window-frame.h (* screen-frame.h rate))
    window-frame))

(fn unit-rect [[ux uy uw uh]]
  (fn [window-frame screen-frame]
    (set window-frame.x (+ screen-frame.x (* screen-frame.w ux)))
    (set window-frame.y (+ screen-frame.y (* screen-frame.h uy)))
    (set window-frame.w (* screen-frame.w uw))
    (set window-frame.h (* screen-frame.h uh))
    window-frame))

(local window-adjustments
       {:top-border-up (nudge 0 -10 0 10)
        :top-border-down (nudge 0 10 0 -10)
        :left-border-left (nudge -10 0 10 0)
        :left-border-right (nudge 10 0 -10 0)
        :bottom-border-down (nudge 0 0 0 10)
        :bottom-border-up (nudge 0 0 0 -10)
        :right-border-left (nudge 0 0 -10 0)
        :right-border-right (nudge 0 0 10 0)
        :move-up (nudge 0 -10 0 0)
        :move-down (nudge 0 10 0 0)
        :move-left (nudge -10 0 0 0)
        :move-right (nudge 10 0 0 0)
        :center-enlarge-with-rate (center-enlarge 0.85)
        :resize-half-left (unit-rect [0 0 0.5 1])
        :resize-half-right (unit-rect [0.5 0 0.5 1])
        :resize-half-top (unit-rect [0 0 1 0.5])
        :resize-half-bottom (unit-rect [0 0.5 1 0.5])})

(fn target-frame [window window-adjustment]
  (window-adjustment (window:frame) (usable-frame (window:screen))))

(fn apply-once [window-adjustment]
  "Apply `window-adjustment` to the focused window a single time."
  (when-let [window (hs.window.focusedWindow)] (push-history!)
            (window:setFrame (target-frame window window-adjustment))))

;; Do it repeatedly =================================
;; ==================================================

(fn near? [a b]
  (<= (math.abs (- a b)) 1))

(fn same-frame? [a b]
  (and (near? a.x b.x) (near? a.y b.y) (near? a.w b.w) (near? a.h b.h)))

(fn keep-anchors [window before target]
  "Where TARGET moves one edge of the window and leaves the opposite one
  where it was BEFORE, keep that edge in place even if the app refused the
  new size: dragging a border of a window at its minimum size must not slide
  the window."
  (let [now (window:frame)
        x (if (and (not (near? target.x before.x))
                   (near? (+ target.x target.w) (+ before.x before.w)))
              (- (+ before.x before.w) now.w)
              now.x)
        y (if (and (not (near? target.y before.y))
                   (near? (+ target.y target.h) (+ before.y before.h)))
              (- (+ before.y before.h) now.h)
              now.y)]
    (when (not (and (near? x now.x) (near? y now.y)))
      (window:setTopLeft {: x : y}))))

(fn repeat-apply [window-adjustment]
  "Repeatedly do `window-adjustment` until its position stabilizes.
  The target is computed once, then re-applied (without animation) while the
  window is neither at the target nor stuck where the previous attempt left
  it. Some apps clamp position against their old size, so one setFrame can
  land short; apps that snap to a grid stop changing and end the loop."
  (when-let [window (hs.window.focusedWindow)] (push-history!)
            (let [before (window:frame)
                  target (target-frame window window-adjustment)]
              (loop [previous nil tries 0]
                    (when (and (< tries 5)
                               (not (same-frame? (window:frame) target))
                               (not (and previous
                                         (same-frame? (window:frame) previous))))
                      (let [current (window:frame)]
                        (window:setFrame target 0)
                        (recur current (+ tries 1)))))
              (keep-anchors window before target))))

(local window-adjusters
       (reduce-kv (fn [adjusters name window-adjustment]
                    (-> adjusters
                        (assoc! name #(apply-once window-adjustment))
                        (assoc! (.. name :-repeatedly)
                                #(repeat-apply window-adjustment))))
                  {} window-adjustments))

;; Shared Functions =================================
;; ==================================================

(fn maximize-window-frame []
  (push-history!)
  (: (hs.window.focusedWindow) :maximize 0))

(fn minimize-window-frame []
  (: (hs.window.focusedWindow) :minimize))

(fn position-window-center [ratio-str window screen]
  "Takes the center-ratio key from config, or default value if not
   provided, and the window center-window-frame was called with,
   and the current screen.  Should calculate the centered
   dimensions of the target window using the ratio values This
   function is advisable."
  (let [frame (: screen :fullFrame)
        [w-percent h-percent] (str.split ratio-str ":")
        w-percent (/ (tonumber w-percent) 100)
        h-percent (/ (tonumber h-percent) 100)
        bounds {:w (* w-percent frame.w) :h (* h-percent frame.h) :x 0 :y 0}]
    (doto window
      (: :setFrameInScreenBounds bounds)
      (: :centerOnScreen))))

(fn center-window-frame []
  (push-history!)
  (let [win (hs.window.focusedWindow)
        prev-duration hs.window.animationDuration
        config (get-config)
        ratio (or (get-in config [:modules :windows :center-ratio]) "80:50")
        screen (hs.screen.primaryScreen)]
    (tset hs.window :animationDuration 0)
    (position-window-center ratio win screen)
    (tset hs.window :animationDuration prev-duration)))

(fn activate-app [app-name]
  (hs.application.launchOrFocus app-name)
  (when-let [app (hs.application.find app-name)] (: app :activate)
            (: app :unhide)))

(fn set-mouse-cursor-at [app-title]
  (let [sf (: (: (hs.application.find app-title) :focusedWindow) :frame)
        desired-point (hs.geometry.point (- (+ sf._x sf._w) (/ sf._w 2))
                                         (- (+ sf._y sf._h) (/ sf._h 2)))]
    (hs.mouse.setAbsolutePosition desired-point)))

(fn show-grid []
  (push-history!)
  (hs.grid.show))

(fn jump-to-last-window []
  (-> (global-filter)
      (: :getWindows hs.window.filter.sortByFocusedLast)
      (. 2)
      (: :focus)))

;; Jumping Windows ==================================
;; ==================================================

(fn jump-window [arrow]
  "Focus the nearest window in the direction of ARROW (:h :j :k :l), like
  Emacs' windmove. Prefers the frontmost of the candidates."
  (let [dir {:h :West :j :South :k :North :l :East}
        names {:h :left :j :below :k :above :l :right}
        win (hs.window.frontmostWindow)]
    (if win
        (: hs.window.filter.defaultCurrentSpace (.. :focusWindow (. dir arrow))
           win true true)
        (minibuffer.message (.. "No window " (. names arrow))))))

(fn jump-window-left []
  (jump-window :h))

(fn jump-window-below []
  (jump-window :j))

(fn jump-window-above []
  (jump-window :k))

(fn jump-window-right []
  (jump-window :l))

;; Emacs-style window commands =====================
;; ==================================================

(fn compare-each [a b]
  "Compare the vectors A and B element by element."
  (or (some #(when (not= $1 0) $1) (map compare a b)) 0))

(fn screen-windows [screen]
  "The visible standard windows on SCREEN in the current Space, ordered left
  to right, then top to bottom."
  (->> (ordered-windows)
       (filter (fn [w]
                 (and (w:isStandard) (w:isVisible)
                      (= (: (w:screen) :id) (screen:id)))))
       (sort-by (fn [w]
                  (let [f (w:frame)] [f.x f.y])) compare-each)))

(fn current-screen []
  (let [win (hs.window.focusedWindow)]
    (or (and win (win:screen)) (hs.screen.mainScreen))))

(fn close-window []
  "Close the focused window, like delete-window."
  (let [win (hs.window.focusedWindow)]
    (if (not win) (minibuffer.message "No window to close")
        (not (win:close)) (minibuffer.message (.. "Can't close " (win:title))))))

(fn toggle-fullscreen []
  (let [win (hs.window.focusedWindow)]
    (if win (win:toggleFullScreen) (minibuffer.message "No window"))))

(fn tile-windows []
  "Give the visible windows of the focused screen equal space, like
  balance-windows: side by side up to three, else in a grid."
  (let [screen (current-screen)
        wins (screen-windows screen)
        n (count wins)]
    (if (= n 0)
        (minibuffer.message "No windows to tile")
        (let [sf (usable-frame screen)
              cols (if (<= n 3) n (math.ceil (math.sqrt n)))
              rows (math.ceil (/ n cols))
              h (/ sf.h rows)]
          (push-history! wins)
          (for [i 0 (- n 1)]
            (let [w (nth wins i)
                  row (// i cols)
                  col (% i cols)
                  ;; The last row spreads its windows over the whole width.
                  in-row (if (= row (- rows 1)) (- n (* row cols)) cols)
                  width (/ sf.w in-row)]
              (w:setFrame {:x (+ sf.x (* col width))
                           :y (+ sf.y (* row h))
                           :w width
                           : h})))))))

(fn split-with-last [side-by-side?]
  "Put the focused window and the one focused before it on the focused
  window's screen, side by side or one above the other."
  (let [wins (: hs.window.filter.defaultCurrentSpace :getWindows
                hs.window.filter.sortByFocusedLast)
        a (hs.window.focusedWindow)
        b (when a
            (find-first (fn [w]
                          (and (not= (w:id) (a:id)) (w:isStandard)))
                        wins))]
    (if (not (and a b))
        (minibuffer.message "Need two windows to split")
        (let [sf (usable-frame (a:screen))]
          (push-history! [a b])
          (if side-by-side?
              (do
                (a:setFrame {:x sf.x :y sf.y :w (/ sf.w 2) :h sf.h})
                (b:setFrame {:x (+ sf.x (/ sf.w 2))
                             :y sf.y
                             :w (/ sf.w 2)
                             :h sf.h}))
              (do
                (a:setFrame {:x sf.x :y sf.y :w sf.w :h (/ sf.h 2)})
                (b:setFrame {:x sf.x
                             :y (+ sf.y (/ sf.h 2))
                             :w sf.w
                             :h (/ sf.h 2)})))
          (a:focus)))))

(fn split-side-by-side [] (split-with-last true))
(fn split-stacked [] (split-with-last false))

(fn rotate-windows [step]
  "Move each visible window of the focused screen into the place of the next
  one (STEP 1) or the previous one (STEP -1), like evil-window-rotate."
  (let [wins (screen-windows (current-screen))
        n (count wins)
        frames (map (fn [w] (w:frame)) wins)]
    (if (< n 2)
        (minibuffer.message "Need two windows to rotate")
        (do
          (push-history! wins)
          (for [i 0 (- n 1)]
            (let [w (nth wins i)]
              (w:setFrame (nth frames (% (+ i step n) n)))))))))

(fn rotate-windows-down [] (rotate-windows 1))
(fn rotate-windows-up [] (rotate-windows -1))

;; Move or resize to a rect =========================
;; ==================================================

(fn rect [rct]
  "Change a window's rect geometry which includes x, y, width, and
  height Takes a rectangle table Performs side-effects to move or
  resize the active window and update history.  Returns nil"
  (push-history!)
  (when-let [win (hs.window.focusedWindow)] (: win :move rct)))

;; Move to screen ==================================
;; ==================================================

(fn move-to-screen [screen]
  "Moves current window onto given hs.screen instance"
  (let [w (hs.window.focusedWindow)
        no-resize true]
    (: w :moveToScreen screen no-resize)))

(local screen-number-canvases (atom []))

;; Move to screen by number =========================
;; ==================================================

(fn show-display-number [idx screen]
  "Shows a big number at the corner of hs.screen.
   To be used as for multi-monitor setups, to easily identify index of
   each screen."
  (let [cs (canvas.new {})
        font-size (/ (. (: screen :frame) :w) 10)]
    (swap! screen-number-canvases conj cs)
    (doto cs
      (: :frame (: screen :frame))
      (: :appendElements [{:action :fill
                           :type :text
                           :frame {:x :0.93 :y 0 :h :1 :w :1}
                           :text (hs.styledtext.new idx
                                                    {:font {:size font-size}
                                                     :color {:red 1
                                                             :green 0.5
                                                             :blue 0
                                                             :alpha 1}})
                           :withShadow true}])
      (: :show))))

(fn show-display-numbers [screens]
  "Shows big number at the corner of each screen.
   To be used as for multi-monitor setups, to easily identify index of
   each screen."
  (let [ss (hs.screen.allScreens)]
    (when (< 1 (count ss))
      (doseq [[idx display]
              (map-indexed (fn [i d] [(+ i 1) d]) (hs.screen.allScreens))]
             (show-display-number idx display)))))

(fn hide-display-numbers []
  "Hides big numbers at the corner of each screen that are used for
   guidance in multi-monitor setups."
  (doseq [c (deref screen-number-canvases)] (: c :delete 0.4))
  (reset! screen-number-canvases []))

(fn monitor-item [screen i]
  "Creates a menu item to move the frontMost window to the specified
  screen index Takes a hs.screen instance and an index integer Returns
  a table-map to add to a config.fnl modal menu"
  {:title (.. "Monitor " i)
   :key (tostring i)
   :group :monitor
   :action (fn [] (when screen (move-to-screen screen)))})

(fn remove-monitor-items [menu]
  "Removes the monitor items from a menu Takes a menu table-map Mutates
  the menu object to remove items with :group :monitor flags Returns
  mutated table-map"
  (->> menu.items
       (remove #(= (. $ :group) :monitor))
       (tset menu :items))
  menu)

(fn add-monitor-items [menu screens]
  "Update a menu by adding an item for each connected monitor Takes a
  menu table-map and a table-list of hs.screens Mutates the menu.items
  by adding items for each monitor Returns mutated modal menu
  table-map"
  (->> screens
       (map-indexed (fn [i screen] (monitor-item screen (+ i 1))))
       (concat menu.items)
       (tset menu :items))
  menu)

(fn enter-window-menu [menu]
  "Handler that can be used when entering the windows menu
  Takes modal menu table-map
  - Hides any previous display numbers
  - Shows display numbers at top right of each screen
  - Removes previous monitor items if any were added
  - Adds monitor items based on currently connected monitors
  Returns mutated modal menu table-map for threading or chaining"
  (let [screens (hs.screen.allScreens)]
    (hide-display-numbers)
    (show-display-numbers screens)
    (remove-monitor-items menu)
    (add-monitor-items menu screens))
  menu)

(fn exit-window-menu [menu]
  "Handler that can be used when exiting the windows menu
  - Removes previous monitor items if any were added
  Returns mutated modal menu table-map for threading or chaining"
  (hide-display-numbers)
  menu)

;; Initialization ===================================
;; ==================================================

(fn init [config]
  "Initializes the windows module
   Performs side effects:
   - Set grid margins from config.fnl like {:grid {:margins [10 10]}}
   - Set the grid dimensions from config.fnl like {:grid {:size \"3x2\"}}"
  (hs.grid.setMargins (or (get-in config [:grid :margins]) [0 0]))
  (hs.grid.setGrid (or (get-in config [:grid :size]) :3x2))
  (when-let [grid-ui (get-in config [:grid :ui])]
            (each [key value (pairs grid-ui)]
              (tset hs.grid.ui key value))))

;; Exports ==========================================
;; ==================================================

(merge {: activate-app
        : center-window-frame
        : enter-window-menu
        : exit-window-menu
        : hide-display-numbers
        : init
        : jump-to-last-window
        : close-window
        : toggle-fullscreen
        : tile-windows
        : split-side-by-side
        : split-stacked
        : rotate-windows-down
        : rotate-windows-up
        : redo
        : remember-frames
        : jump-window-above
        : jump-window-below
        : jump-window-left
        : jump-window-right
        : maximize-window-frame
        : minimize-window-frame
        : move-to-screen
        : position-window-center
        : rect
        : set-mouse-cursor-at
        : show-display-numbers
        : show-grid
        : usable-frame
        : undo} window-adjusters)
