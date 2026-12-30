"
Homerow / Vimium style keyboard hints for macOS.

`show-hints` labels the clickable elements on screen (the windows, panels of
menu-bar apps such as the emoji picker, the frontmost app's menu bar, status
menus and the Dock) with short home-row labels found through the Accessibility
API. Typing a label clicks the element (AXPress when the element supports it
and no modifier is held). Modifiers held on its last key are held for the
click, e.g. Cmd to open a link in a new tab. Before the last key:

  r                right click
  t                double click
  h                hover: move the pointer there without clicking
  Shift-H          press and hold, e.g. for a button's menu
                   (each of these keys again goes back to a click)
  g                drag: the label picks what to drag, a second one where
                   to; modifiers on its last key are held, e.g. Alt to copy
  y                copy text: labels go over the text on screen instead,
                   a line at a time in web pages; the label picks where it
                   starts, a second one where it ends. Web text is selected
                   too, so Shift with the arrow keys can still extend it
  v                caret mode: labels go over web text a line at a time,
                   and the label puts a cursor at its start, which h/l move
                   a character, j/k a line on screen and 0/$ to the line's
                   ends, and Vim's w/b/e/ge and W/B/E/gE by words, )/( by
                   sentences, }/{ to a paragraph's end and start, and
                   ]]/[[ and ][/[] to headings and the ends of the
                   sections they start; C-e/C-y scroll a line, C-f/C-b
                   a page and C-d/C-u half a page, the cursor along; v, as
                   in Vim, selects from the character under it and V
                   whole lines, then y copies, o goes to the other end and
                   ESC stops selecting; ESC, C-g or q leaves.
                   Chromium's selection is drawn over the page, as it
                   can't be set; y or Cmd-C copies it
  DEL              delete the last typed character, or the first pick
  x                clear the text selected in the web pages on screen (but
                   Chromium's) and in the focused text field
  Shift-P          park: stay in hint mode after each action, e.g. to
                   Cmd-click several files; Shift-P again leaves
  SPC              voice: labels become numbers to say, \"12\", \"right click
                   12\", or say what's on it, \"click Downloads\"; in Korean
                   and Japanese too (12번 클릭, 12番をクリック). Digits
                   typed pick a number too, RET when it's a prefix of
                   another. SPC again, or \"stop dictation\", goes back
                   to keys. Whisper makes out the language, but hears
                   better told: a e k j (or \"switch to auto\",
                   \"switch to English\", \"한국어로 전환\", \"日本語に
                   切り替え\"...) listen for any, English, Korean or
                   Japanese from then on
  /                switch to `search`
  TAB              switch to scroll mode (`scroll-mode`); TAB there
                   switches back
  ?                show or hide the bindings HUD, in scroll mode too
  ESC / C-g        cancel

Status items of a menu bar hidden by a full screen app are labelled where
they show once it comes back; picking one brings it back and opens it.

A HUD in the bottom right corner of the main screen lists these bindings;
once hidden with ?, it stays hidden until ? shows it again.
Synthetic clicks put the pointer back where it was.

`search` is a Shortcat style alternative in the minibuffer (lib/minibuffer.fnl):
type part of the text of anything clickable on screen, a window title or a menu
item of the frontmost app. Matches on screen are outlined; RET clicks the
selected one, S-RET right clicks, s-RET Cmd-clicks, C-RET double clicks and
M-RET hovers.
"

(require-macros :lib.clojure)
(local c (require :lib.core))
(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))
(local vh (require :lib.voice-hints))
(local which-key (require :lib.which-key))
(local theme (require :lib.theme))
(local {: ordered-windows} (require :lib.ordered-windows))

(local log (hs.logger.new :hints.fnl :info))
(local types hs.eventtap.event.types)

;; g is left out so that C-g can always cancel.
(local hint-chars :sadfjklewcmpuio)
(local max-visited 8000)
(local time-budget-ns 1.5e9)
(local max-windows 10)
;; Keeping scans from holding up Hammerspoon (one table: a chunk can only
;; have 200 locals).
(local scan {;; A scan this slow (ms) is logged, with where the time went.
             :slow-ms 500
             ;; Seconds an app gets to answer one accessibility request while
             ;; hints scan; macOS waits 6 s by default, and Hammerspoon can't take
             ;; keys meanwhile.
             :ax-timeout 0.3
             ;; The time budget (ns) of a rescan. Keys typed during a scan wait
             ;; for it, and if it takes too long, macOS stops waiting and sends
             ;; them on to the app.
             :rescan-ns 4e8
             ;; Roles whose subrole no pick, action or scroll area looks at:
             ;; the walk doesn't ask theirs, a request each.
             :plain-roles {:AXLink true
                           :AXStaticText true
                           :AXHeading true
                           :AXImage true
                           :AXRow true
                           :AXCell true
                           :AXColumn true
                           :AXWebArea true
                           :AXScrollArea true
                           :AXScrollBar true
                           :AXSplitter true
                           :AXSplitGroup true
                           :AXToolbar true
                           :AXTabGroup true
                           :AXMenuButton true
                           :AXPopUpButton true
                           :AXComboBox true
                           :AXTextArea true
                           :AXCheckBox true
                           :AXRadioButton true
                           :AXMenuBar true
                           :AXMenuItem true
                           :AXTable true
                           :AXOutline true}})

;; Label colours come from the theme's hint-* roles (lib/theme.fnl), read as
;; drawn: labels take the colour of the pending action, or the parked one while
;; parked (batppuccin's sky for right click, green double, flamingo hold, yellow
;; hover, blue drag, red copy, teal caret, peach parked); the caret mode cursor
;; is the theme's cursor colour, as Emacs's is.
(local palette
       (setmetatable {}
                     {:__index #(when (= (type $2) :string)
                                  (. theme.palette (.. :hint- $2)))}))

(local font-size 16)
(local pad-x 5)
(local pad-y 2)

(local font-name (let [preferred :D2CodingLigatureNF]
                   (if (c.includes? (hs.styledtext.fontNames) preferred)
                       preferred
                       :Menlo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Geometry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn intersection [a b]
  (let [x1 (math.max a.x b.x)
        y1 (math.max a.y b.y)
        x2 (math.min (+ a.x a.w) (+ b.x b.w))
        y2 (math.min (+ a.y a.h) (+ b.y b.h))]
    (when (and (> x2 x1) (> y2 y1))
      {:x x1 :y y1 :w (- x2 x1) :h (- y2 y1)})))

(fn bounds [rects]
  "The smallest rectangle containing every one of RECTS."
  (let [x1 (math.min (table.unpack (c.map #$.x rects)))
        y1 (math.min (table.unpack (c.map #$.y rects)))
        x2 (math.max (table.unpack (c.map #(+ $.x $.w) rects)))
        y2 (math.max (table.unpack (c.map #(+ $.y $.h) rects)))]
    {:x x1 :y y1 :w (- x2 x1) :h (- y2 y1)}))

(fn inside? [rect point]
  (and (>= point.x rect.x) (< point.x (+ rect.x rect.w)) (>= point.y rect.y)
       (< point.y (+ rect.y rect.h))))

(fn contains? [outer inner]
  (and (<= outer.x inner.x) (<= outer.y inner.y)
       (>= (+ outer.x outer.w) (+ inner.x inner.w))
       (>= (+ outer.y outer.h) (+ inner.y inner.h))))

(fn center [rect]
  {:x (+ rect.x (/ rect.w 2)) :y (+ rect.y (/ rect.h 2))})

(fn subtract [rect hole]
  "The parts of RECT outside HOLE, as up to four rectangles."
  (let [cut (intersection rect hole)]
    (if (not cut) [rect]
        (let [right (+ rect.x rect.w)
              bottom (+ rect.y rect.h)
              pieces [{:x rect.x :y rect.y :w rect.w :h (- cut.y rect.y)}
                      {:x rect.x
                       :y (+ cut.y cut.h)
                       :w rect.w
                       :h (- bottom cut.y cut.h)}
                      {:x rect.x :y cut.y :w (- cut.x rect.x) :h cut.h}
                      {:x (+ cut.x cut.w)
                       :y cut.y
                       :w (- right cut.x cut.w)
                       :h cut.h}]]
          (c.filter #(and (> $.w 0) (> $.h 0)) pieces)))))

(local merge-pieces
       ;; The helpers are made once, here: with metadata on, every closure made
       ;; records its arglist, and these run for every element of a scan.
       (let [join (fn [a b]
                    (if (and (= a.x b.x) (= a.w b.w)
                             (or (= (+ a.y a.h) b.y) (= (+ b.y b.h) a.y)))
                        {:x a.x :y (math.min a.y b.y) :w a.w :h (+ a.h b.h)}
                        (and (= a.y b.y) (= a.h b.h)
                             (or (= (+ a.x a.w) b.x) (= (+ b.x b.w) a.x)))
                        {:x (math.min a.x b.x) :y a.y :w (+ a.w b.w) :h a.h}))
             ;; The first two pieces that join, and what they join into.
             joinable (fn [ps]
                        (accumulate [found nil i a (ipairs ps) &until found]
                          (accumulate [found nil j b (ipairs ps) &until found]
                            (when (> j i)
                              (when-let [ab (join a b)] [i j ab])))))]
         (fn merge-pieces [pieces]
           "Join pieces sharing a whole edge, which cutting by several holes leaves
  apart, e.g. a row's strips above and beside two overlapping windows."
           ;; PIECES is fresh, from `uncovered`: joined in place, as a transient.
           (if-let [[i j ab] (joinable pieces)]
                   (merge-pieces (doto pieces (tset i ab) (table.remove j)))
                   pieces))))

(local uncovered
       (let [cut (fn [pieces hole]
                   ;; Collected in place: this runs for every element of a scan,
                   ;; within its time budget.
                   (let [cut (c.transient [])]
                     (doseq [p pieces q (subtract p hole)] (c.conj! cut q))
                     (merge-pieces (c.persistent! cut))))
             larger (fn [best p]
                      (if (or (not best) (> (* p.w p.h) (* best.w best.h))) p
                          best))]
         (fn uncovered [rect holes]
           "The largest part of RECT outside every one of HOLES, or nil if they cover
  it entirely, e.g. the uncovered half of a list row under another window."
           (c.reduce larger nil (c.reduce cut [rect] holes)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Accessibility tree
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn attr [element name]
  "Read an AX attribute, returning nil if the element has gone stale."
  (let [(ok value) (pcall #(: element :attributeValue name))]
    (when ok value)))

(fn has-action? [element names]
  (let [(ok actions) (pcall #(: element :actionNames))]
    (and ok actions (c.some #(c.includes? names $) actions))))

(local clickable-roles {:AXButton true
                        :AXLink true
                        :AXCheckBox true
                        :AXRadioButton true
                        :AXPopUpButton true
                        :AXMenuButton true
                        :AXComboBox true
                        :AXTextField true
                        :AXTextArea true
                        :AXDisclosureTriangle true
                        :AXMenuBarItem true
                        :AXMenuItem true
                        :AXRow true
                        :AXSlider true
                        :AXIncrementor true
                        :AXColorWell true
                        :AXDockItem true})

;; Clickable elements whose children are never worth a hint of their own, plus
;; content that never contains anything clickable.
(local leaf-roles {:AXButton true
                   :AXLink true
                   :AXCheckBox true
                   :AXRadioButton true
                   :AXPopUpButton true
                   :AXMenuButton true
                   :AXComboBox true
                   :AXTextField true
                   :AXTextArea true
                   :AXDisclosureTriangle true
                   :AXMenuBarItem true
                   :AXSlider true
                   :AXIncrementor true
                   :AXDockItem true
                   :AXStaticText true
                   :AXImage true
                   :AXScrollBar true
                   :AXValueIndicator true
                   :AXSplitter true})

;; Scroll bar parts are AXButtons too.
(local skipped-subroles {:AXIncrementArrow true
                         :AXDecrementArrow true
                         :AXIncrementPage true
                         :AXDecrementPage true})

;; Notification Center's cards: pressing one opens it (or expands a stack).
(local notification-subroles
       {:AXNotificationCenterAlert true
        :AXNotificationCenterBanner true
        :AXNotificationCenterAlertStack true
        :AXNotificationCenterBannerStack true})

(fn focusable? [element]
  (let [(ok settable) (pcall #(: element :isAttributeSettable :AXFocused))]
    (and ok settable)))

(fn degenerate? [frame]
  (or (<= frame.w 1) (<= frame.h 1)))

(fn within-parent? [element]
  (let [frame (attr element :AXFrame)
        parent (attr element :AXParent)
        outer (and parent (attr parent :AXFrame))]
    (or (not frame) (not outer) (degenerate? outer)
        (contains? {:x (- outer.x 1)
                    :y (- outer.y 1)
                    :w (+ outer.w 2)
                    :h (+ outer.h 2)} frame))))

(fn clickable? [element role subrole in-row? _ parent-role]
  (if (. skipped-subroles subrole)
      false
      (. notification-subroles subrole)
      true
      ;; Notification Center's widgets, which open their app when clicked.
      (and (= parent-role :AXOpaqueProviderGroup) (= role :AXGroup))
      true
      ;; Table cells are reachable through their row; free-standing cells
      ;; (e.g. Chromium grids) are not.
      (= role :AXCell)
      (not in-row?)
      ;; A row's text that can't take focus is just its label, such as a file
      ;; name in Finder's list view, and the row already has a hint.
      (and in-row? (or (= role :AXTextField) (= role :AXTextArea)))
      (focusable? element)
      ;; Text that can be pressed and focused is an item, e.g. Calendar's
      ;; events; web page text is neither. Calendar keeps the events hidden
      ;; behind "+N more" with stale frames sticking out of their day, so the
      ;; text must lie within its container.
      (= role :AXStaticText)
      (and (has-action? element [:AXPress]) (focusable? element)
           (within-parent? element))
      ;; Finder icon view items are images with an Open action.
      (= role :AXImage)
      (has-action? element [:AXOpen :AXPress])
      (. clickable-roles role)
      true
      false))

(fn now [] (hs.timer.absoluteTime))

(fn scan.short-timeouts [on?]
  "Make apps that are slow to answer accessibility requests time out after
  `scan.ax-timeout`, or back to macOS's default."
  (pcall #(: (hs.axuielement.systemWideElement) :setTimeout
             (if on? scan.ax-timeout 0))))

(local min-shown 8)

(fn shown-enough? [shown frame]
  "Whether SHOWN, the part of FRAME that is scrolled into view and uncovered,
  is big enough to label: at least `min-shown` each way, or half of a smaller
  element, so that a sliver of a row at the edge of a list is not."
  (and shown (>= shown.w (math.min min-shown (/ frame.w 2)))
       (>= shown.h (math.min min-shown (/ frame.h 2)))))

(local table-roles {:AXTable true :AXOutline true})

(fn header-extent [table-element]
  "The area TABLE-ELEMENT's column header covers, if it has one. Finder's
  header is a zero-height group whose buttons float over the rows."
  (let [header (attr table-element :AXHeader)
        frame (and header (attr header :AXFrame))]
    (when frame
      (let [children (c.keep #(attr $ :AXFrame)
                             (or (attr header :AXChildren) []))
            rects (if (degenerate? frame) children (c.conj children frame))]
        (when (c.seq rects)
          (let [b (bounds rects)
                x1 (math.min b.x frame.x)
                x2 (math.max (+ b.x b.w) (+ frame.x frame.w))]
            (values header {:x x1 :y b.y :w (- x2 x1) :h b.h})))))))

(fn collect-tree [root {: clip : occluders : window : panel} acc budget pick?]
  "Walk ROOT's accessibility tree and append a candidate to ACC for every
  element satisfying PICK? (default `clickable?`) that is visible: inside CLIP
  (narrowed by each enclosing scroll area) and not entirely under the
  OCCLUDERS, the frames of windows in front, or under the column header of
  its table, which rows scroll beneath. A partly covered element is labelled
  on its largest uncovered part. Subtrees that are scrolled out or
  fully covered by another window are skipped, and so are those of Chromium's
  collapsed 1px elements; a single zero-size layer is walked through, though,
  such as the header of Finder's list view, which holds its column buttons.
  The pids of apps showing web content are recorded in BUDGET.web-pids, and
  candidates inside it are marked `web?`, the web area they are in."
  ;; ACC and BUDGET are the caller's fresh tables, filled in as transients:
  ;; this walks thousands of elements.
  (let [pid (and window (: window :pid))
        ;; Set by collect-candidates: possible scroll areas, kept for TAB.
        scroll-acc budget.scroll-acc
        ;; And everything shown, whatever PICK? says, for `scan.repick`.
        seen budget.seen]
    (fn visit [element clip occluders in-row? in-web? thin? parent-role]
      (c.assoc! budget :visited (+ budget.visited 1))
      (when (and (< budget.visited max-visited) (< (now) budget.deadline))
        ;; The frame first: an element out of sight or covered costs no
        ;; more requests.
        (let [frame (attr element :AXFrame)
              visible (and frame (intersection frame clip))
              pass-through? (and frame (degenerate? frame) (not thin?)
                                 (inside? clip frame))]
          (when (or (= frame nil) pass-through?
                    (and visible (not (degenerate? frame))
                         (not (c.some #(contains? $ visible) occluders))))
            (let [role (attr element :AXRole)
                  subrole (when (not (. scan.plain-roles role))
                            (attr element :AXSubrole))]
              (let [shown (and visible (not (degenerate? frame))
                               (uncovered visible occluders))
                    enough? (shown-enough? shown frame)
                    cand (when enough?
                           {: element
                            : role
                            : subrole
                            :frame shown
                            : window
                            : panel
                            :web? in-web?
                            : in-row?
                            : parent-role})]
                (when (and seen cand) (c.conj! seen cand))
                (when (and cand
                           ((or pick? clickable?) element role subrole in-row?
                                                  in-web? parent-role))
                  (c.conj! acc cand))
                (when (and scroll-acc enough?
                           (or (= role :AXScrollArea)
                               (and in-web? (= role :AXGroup))))
                  (c.conj! scroll-acc
                           {: element
                            : role
                            : subrole
                            :frame shown
                            : window
                            : panel
                            :web? in-web?})))
              (when (and pid budget.web-pids (= role :AXWebArea))
                (c.assoc! budget.web-pids pid true))
              ;; A menu bar item's menu is only worth walking while it is open.
              (when (or (not (. leaf-roles role))
                        (and (= role :AXMenuBarItem) (attr element :AXSelected)))
                (let [clip (if (and visible (= role :AXScrollArea)) visible
                               clip)
                      in-row? (or in-row? (= role :AXRow))
                      in-web? (or in-web? (and (= role :AXWebArea) element))
                      (header covered) (when (. table-roles role)
                                         (header-extent element))
                      under-header (if covered (c.conj occluders covered)
                                       occluders)]
                  (doseq [child (or (attr element :AXChildren) [])]
                         (visit child clip
                                (if (= child header) occluders under-header)
                                in-row? in-web? (or thin? pass-through?) role)))))))))

    (visit root clip occluders false false false)))

(fn screen-frame [rect]
  "The full frame of the screen RECT is mostly on."
  (: (or (hs.screen.find (center rect)) (hs.screen.mainScreen)) :fullFrame))

(fn on-screen-frame [rect]
  "Clip RECT to the screen it is mostly on."
  (intersection rect (screen-frame rect)))

;; Clicks this close outside a window's edge go to the window, to resize it.
(local resize-margin 4)

;; Overlay windows (see `painted-frames`) have the AXUnknown subrole, unlike
;; windows, dialogs and panels.
(fn scan.overlay? [subrole frame screen]
  "Whether a window with SUBROLE and FRAME is a transparent overlay as large
  as its SCREEN."
  (and (= subrole :AXUnknown) (>= frame.w (* 0.9 screen.w))
       (>= frame.h (* 0.9 screen.h))))

(fn scan.click-through? [win frame]
  "Whether clicks at a few points spread over WIN's FRAME reach other apps,
  i.e. WIN only draws on part of itself, e.g. a desktop pet, rather than
  covering the screen, e.g. a presentation."
  (let [pid (: (: win :application) :pid)]
    (c.some (fn [[fx fy]]
              (let [(ok hit) (pcall hs.axuielement.systemElementAtPosition
                                    (+ frame.x (* fx frame.w))
                                    (+ frame.y (* fy frame.h)))]
                (and ok hit (not= (: hit :pid) pid))))
            [[0.5 0.5] [0.25 0.25] [0.75 0.25] [0.25 0.75] [0.75 0.75]])))

;; The status menu items' windows, on the status window level.
(local status-layer 25)

(fn scan.window-owners [infos ?layer]
  "The apps owning a window among INFOS, `hs.window.list`'s, on ?LAYER if
  given. The window server lists windows in a few milliseconds, while asking
  every app over accessibility takes a request each, and an app that doesn't
  answer, such as each of Safari's web content processes, costs a timeout.
  Looking the owners up by pid also beats listing all running apps, which
  takes tens of milliseconds when its cache is cold."
  (->> infos
       ;; The window server's own windows, such as the menu bar's backdrop
       ;; while Control Center is open, belong to no app.
       (c.keep #(when (and (or (= nil ?layer) (= $.kCGWindowLayer ?layer))
                           (not= $.kCGWindowOwnerName "Window Server"))
                  $.kCGWindowOwnerPID))
       (c.distinct)
       (c.keep hs.application.applicationForPID)))

(fn screen-clip []
  (bounds (c.map #(: $ :fullFrame) (hs.screen.allScreens))))

;; pid -> {:until :wait}, for apps too slow to answer for now.
(local unresponsive-pids (c.atom {}))

(fn app-attribute [app name]
  "Read attribute NAME of APP's accessibility element. Some processes never
  answer accessibility requests (e.g. WebKit content processes), and others
  are only busy for a moment, e.g. an alert's app still starting up; a slow
  one is skipped for a while, twice as long each time it is slow again."
  (let [pid (: app :pid)
        skipped (. (c.deref unresponsive-pids) pid)
        clock (hs.timer.secondsSinceEpoch)]
    (when (not (and skipped (< clock skipped.until)))
      (let [element (hs.axuielement.applicationElement app)
            _ (pcall #(: element :setTimeout 0.1))
            started (now)
            value (attr element name)
            wait (if skipped (math.min 900 (* 2 skipped.wait)) 30)]
        (c.swap! unresponsive-pids c.assoc pid
                 (when (> (- (now) started) 5e7)
                   {:until (+ clock wait) : wait}))
        value))))

;; Windows of agent apps that are drawn as overlays rather than panels.
(local skipped-panel-subroles {:AXUnknown true})

(local max-overlay-depth 6)

(fn painted-frames [win]
  "The frames WIN actually draws over the windows below it. Notification
  Center draws its alerts and widgets on a transparent window as large as the
  screen, and Gogh its avatar (exposing nothing inside), so such a window is
  looked through, along with the layers inside it spanning (nearly) the
  screen's width or height, down to the cards on it."
  (let [frame (attr win :AXFrame)
        screen (and frame (screen-frame frame))]
    (if (not frame) [] (not (or (contains? frame screen)
                                (scan.overlay? (attr win :AXSubrole) frame
                                               screen)))
        [frame] (let [layer? (fn [f depth]
                              (and (< depth max-overlay-depth)
                                   (or (>= f.w (* 0.9 screen.w))
                                       (>= f.h (* 0.9 screen.h)))))]
                 (fn visit [element depth]
                   (let [f (attr element :AXFrame)]
                     (if (not f) [] (layer? f depth)
                         (c.mapcat #(visit $ (+ depth 1))
                                   (or (attr element :AXChildren) []))
                         (and (> f.w 1) (> f.h 1)) [f] [])))

                 (visit win 0)))))

(fn window-order [infos]
  "Window id -> position in the on-screen stacking order, front first, from
  INFOS, `hs.window.list`'s for the windows on screen."
  (into {} (c.map-indexed (fn [i info] [info.kCGWindowNumber (+ i 1)]) infos)))

(fn window-roots [infos floating ?panels]
  "Visible standard windows, front to back, of INFOS, `hs.window.list`'s for
  the windows on screen, each clipped to its screen and
  occluded by the windows in front of it, including their resize margins,
  and by the FLOATING panel frames in front of it (a panel's window can lie
  behind, e.g. Steam's). A window in front of one of the ?PANELS roots
  occludes it in turn. A transparent overlay as large as the screen, such as
  Gogh's desktop avatar, only occludes what it draws."
  (let [order (window-order infos)
        step (fn [{: roots : occluders &as acc} win]
               ;; A tooltip goes away as soon as the pointer moves to click.
               (if (or (>= (length roots) max-windows)
                       (= (: win :role) :AXHelpTag))
                   acc
                   (let [frame (: win :frame)
                         clip (on-screen-frame frame)
                         element (hs.axuielement.windowElement win)
                         rank (or (. order (: win :id)) math.huge)
                         above (c.concat (c.filter #(or (= $.rank math.huge)
                                                        (< $.rank rank))
                                                   floating)
                                         occluders)
                         covers (if (scan.overlay? (: win :subrole) frame
                                                   (screen-frame frame))
                                    (let [painted (painted-frames element)]
                                      (if (and (= 0 (length painted))
                                               (not (scan.click-through? win
                                                                         frame)))
                                          [frame]
                                          painted))
                                    [{:x (- frame.x resize-margin)
                                      :y (- frame.y resize-margin)
                                      :w (+ frame.w (* 2 resize-margin))
                                      :h (+ frame.h (* 2 resize-margin))}])]
                     ;; The panel roots, fresh from `panel-roots`, are occluded
                     ;; in place, as their callers hold them.
                     (doseq [panel
                             (or ?panels [])
                             :when
                             (< rank panel.rank)
                             f
                             covers]
                            (c.conj! panel.occluders f))
                     {:roots (if (and clip
                                      (not (c.some #(contains? $ clip) above)))
                                 (c.conj roots
                                         {: element
                                          : clip
                                          :occluders above
                                          :window win})
                                 roots)
                      :occluders (c.concat occluders covers)})))]
    (. (c.reduce step {:roots [] :occluders []} (ordered-windows true infos))
       :roots)))

(fn panel-roots [infos clip]
  "Windows of agent (menu-bar-only) apps, which `hs.window.orderedWindows`
  leaves out, e.g. the Emoji & Symbols picker and Character Viewer, and
  system alerts such as a crash report. A popover can extend far past its
  anchor window, so each panel is clipped to the bounds of its window and
  popovers. Panels are taken front to back, each covered by those in front,
  as alerts pile up in the middle of the screen. Apps with windows only on
  the status item layer are left to `chrome-roots`. Returns the roots and the
  frames they cover. INFOS is `hs.window.list`'s for the windows on screen."
  (let [order (window-order infos)
        panel (fn [win]
                (let [popovers (c.keep #(when (= (attr $ :AXRole) :AXPopover)
                                          (attr $ :AXFrame))
                                       (or (attr win :AXChildren) []))
                      covered (c.concat (painted-frames win) popovers)
                      panel-clip (and (> (length covered) 0)
                                      (intersection clip (bounds covered)))
                      (ok hs-win) (pcall #(: win :asHSWindow))
                      id (and ok hs-win (: hs-win :id))]
                  (when panel-clip
                    {:element win
                     :clip panel-clip
                     : covered
                     : id
                     :rank (or (and id (. order id)) math.huge)})))
        ;; Status items are the menu bar's (see `chrome-roots`): on macOS 27,
        ;; MenuBarAgent draws them all, on windows as wide as the menu bar.
        panels (->> (scan.window-owners (c.remove #(= $.kCGWindowLayer
                                                      status-layer)
                                                  infos))
                    (c.mapcat (fn [app]
                                ;; Hammerspoon is an agent app too: skip our own overlays.
                                (if (and (= (: app :kind) 0)
                                         (not= (: app :pid)
                                               hs.processInfo.processID))
                                    (c.keep #(when (not (. skipped-panel-subroles
                                                           (attr $ :AXSubrole)))
                                               (panel $))
                                            (or (app-attribute app :AXWindows)
                                                []))
                                    [])))
                    ;; table.sort, as ties (windows without an id) have
                    ;; always come out in its order.
                    (#(doto $
                        (table.sort #(< $1.rank $2.rank)))))
        {: roots : frames} (c.reduce (fn [{: roots : frames} panel]
                                       {:roots (if (c.some #(contains? $
                                                                       panel.clip)
                                                           frames)
                                                   roots
                                                   (c.conj roots
                                                           {:element panel.element
                                                            :clip panel.clip
                                                            :occluders (c.vec frames)
                                                            :rank panel.rank
                                                            :panel {:id panel.id
                                                                    :frame panel.clip}}))
                                        :frames (c.into-vec frames
                                                            (c.map (fn [f]
                                                                     {:x f.x
                                                                      :y f.y
                                                                      :w f.w
                                                                      :h f.h
                                                                      :rank panel.rank})
                                                                   panel.covered))})
                                     {:roots [] :frames []} panels)]
    (values roots frames)))

(fn hidden-bar-frame [frame]
  "Where FRAME, a status item's, shows once its menu bar does, if the menu bar
  is hidden now, e.g. by a full screen app: hidden, the bar slides up past the
  screen's top edge, so the item's bottom lies as far above the edge as its top
  will lie below it."
  (when (and frame (not (degenerate? frame)))
    (let [x (+ frame.x (/ frame.w 2))
          bottom (+ frame.y frame.h)]
      (c.some (fn [screen]
                (let [full (: screen :fullFrame)]
                  (when (and (>= x full.x) (< x (+ full.x full.w))
                             (<= bottom full.y))
                    {:x frame.x
                     :y (- (* 2 full.y) bottom)
                     :w frame.w
                     :h frame.h}))) (hs.screen.allScreens)))))

(fn chrome-roots [clip infos]
  "The frontmost app's menu bar, every app's status menu items and the Dock.
  Status items of a hidden menu bar are returned as candidates of their own,
  labelled where they will show: pressing one brings the menu bar back.
  INFOS is `(hs.window.list true)`'s, which lists the status items' windows
  whether the menu bar shows or not."
  (let [root (fn [element] {: element : clip :occluders []})
        menubar (-?> (hs.application.frontmostApplication)
                     (hs.axuielement.applicationElement)
                     (attr :AXMenuBar))
        ;; Each status item, as a root, or as a candidate where it shows once
        ;; its hidden bar does; app by app, each item read as it's found.
        items (->> (scan.window-owners infos status-layer)
                   ;; Background-only processes never own menu extras.
                   (c.filter #(>= (: $ :kind) 0))
                   (c.mapcat (fn [app]
                               (if-let [extras
                                        (app-attribute app :AXExtrasMenuBar)]
                                       ;; The container reports a bogus off-screen frame; its
                                       ;; items don't.
                                       (c.map (fn [item]
                                                (if-let [shown
                                                         (hidden-bar-frame (attr item
                                                                                 :AXFrame))]
                                                        {:hidden {:element item
                                                                  :role :AXMenuBarItem
                                                                  :subrole (attr item
                                                                                 :AXSubrole)
                                                                  :frame shown
                                                                  :hidden-bar? true}}
                                                        {:root (root item)}))
                                              (or (attr extras :AXChildren) []))
                                       []))))
        dock (hs.application.get :com.apple.dock)]
    (values (c.concat (if menubar [(root menubar)] []) (c.keep #$.root items)
                      (if dock
                          [(root (hs.axuielement.applicationElement dock))]
                          [])) (c.keep #$.hidden items))))

(fn dedupe [candidates]
  "Drop candidates that would put a second label on the same spot, such as a
  row and the free-standing cell inside it."
  (let [seen {}]
    (c.filter (fn [cand]
                (let [p (center cand.frame)
                      key (.. (math.floor (/ p.x 4)) ":" (math.floor (/ p.y 4)))]
                  (when (not (. seen key))
                    (c.assoc! seen key true)))) candidates)))

;; The pids of the apps woken so far.
(local woken-pids (c.atom {}))

(fn chromium? [app]
  "Chromium and Electron apps ship a crashpad handler with their framework.
  An app without a bundle (a helper that's still launching) makes :path throw."
  (let [(ok path) (pcall #(: app :path))
        frameworks (.. (or (and ok path) "") :/Contents/Frameworks)]
    ;; The directory is read only as far as the first handler.
    (and (hs.fs.attributes frameworks)
         (accumulate [found false name (hs.fs.dir frameworks) &until found]
           (let [helpers (.. frameworks "/" name :/Helpers/)]
             (and (name:match "%.framework$")
                  (or (hs.fs.attributes (.. helpers :chrome_crashpad_handler))
                      (hs.fs.attributes (.. helpers :browser_crashpad_handler))
                      false)))))))

(fn wake [app]
  "Electron and Chromium only build their web accessibility tree once an
  assistive app asks for it, which AXManualAccessibility does without the
  side effects of AXEnhancedUserInterface. Some Chromium builds (e.g. the
  ChatGPT app) don't support it, and get AXEnhancedUserInterface instead.
  Safari (WebKit) builds the tree the first time a client lists the web
  view's children. Either way it arrives asynchronously, up to a few seconds
  later. Returns true if APP was asked to build a tree."
  (let [element (hs.axuielement.applicationElement app)
        set! (fn [name]
               (let [(ok result) (pcall #(: element :setAttributeValue name
                                            true))]
                 (and ok result true)))]
    (pcall #(: element :setTimeout 0.5))
    (or (set! :AXManualAccessibility)
        ;; Reported as not implemented, yet it builds the tree.
        (and (chromium? app) (do
                               (set! :AXEnhancedUserInterface)
                               true)) false)))

(fn wake-web-content [roots]
  "Wake every app with a window among ROOTS, and the frontmost one, the
  first time it is seen. Returns the newly seen pids, each mapped to whether
  it was asked to build a web tree."
  (let [front (hs.application.frontmostApplication)
        apps (cond-> (c.keep #(and $.window (: $.window :application)) roots)
                     front (c.conj front))]
    (c.reduce (fn [fresh app]
                (let [pid (: app :pid)]
                  (if (. (c.deref woken-pids) pid)
                      fresh
                      (do
                        (c.swap! woken-pids c.assoc pid true)
                        (c.assoc fresh pid (wake app)))))) {}
              apps)))

(fn collect-candidates [?pick ?chrome? ?budget-ns]
  "The candidates on screen, and what the rescan needs: the pids woken for
  the first time, the pids showing web content and their web hint counts;
  and as :scanned, each panel and window walked with its possible scroll
  areas, so that scroll mode needn't walk them again.
  ?PICK replaces `clickable?`, and leaves out the menu bar and the Dock unless
  ?CHROME? is set."
  (scan.short-timeouts true)
  (let [acc []
        budget {:visited 0
                :deadline (+ (now) (or ?budget-ns time-budget-ns))
                :web-pids {}}
        started (now)
        clip (screen-clip)
        infos (or (hs.window.list true) [])
        (panels floating) (panel-roots infos clip)
        windows (window-roots infos floating panels)
        ;; Each panel and window walked, with its possible scroll areas.
        scanned []
        ;; What the walk showed, for `scan.repick`: :roots, from the panels
        ;; and windows, and :chrome, from the menu bars and the Dock.
        seen {:roots []}
        fresh (wake-web-content windows)
        ;; When each step of the walk ended, a transient.
        marks [[:setup (now)]]
        timed (fn [what f]
                (let [result (f)]
                  (c.conj! marks [what (now)])
                  result))]
    (c.assoc! budget :seen seen.roots)
    (doseq [root panels] (c.assoc! budget :scroll-acc [])
           (c.conj! scanned [root budget.scroll-acc])
           (timed :panels #(collect-tree root.element root acc budget ?pick)))
    (doseq [root windows] (c.assoc! budget :scroll-acc [])
           (c.conj! scanned [root budget.scroll-acc])
           (timed (let [app (: root.window :application)]
                    (if app (: app :name) :window))
                  #(collect-tree root.element root acc budget ?pick)))
    (c.assoc! budget :scroll-acc nil)
    (when (or (not ?pick) ?chrome?)
      (c.assoc! seen :chrome [])
      (c.assoc! budget :seen seen.chrome)
      (doseq [root
              (timed "menu bars" #(let [(roots hidden-bar) (chrome-roots clip
                                                                         infos)]
                                    (doseq [cand hidden-bar] (c.conj! acc cand)
                                           (c.conj! seen.chrome
                                                    (c.assoc cand :keep? true)))
                                    roots))]
             (timed "menu bar items and Dock"
                    #(collect-tree root.element root acc budget ?pick))))
    (let [result (dedupe acc)
          web-hints (c.frequencies (c.keep #(when (and $.web? $.window)
                                              (: $.window :pid))
                                           result))]
      (when (or (>= budget.visited max-visited) (>= (now) budget.deadline))
        (log.wf "Out of budget after %d elements in %.0f ms: some hints are missing"
                budget.visited (/ (- (now) started) 1e6)))
      (let [ms (/ (- (now) started) 1e6)
            timings (c.map-indexed (fn [i [what t]]
                                     [what
                                      (- t (if (= i 0) started (. marks i 2)))])
                                   marks)
            ;; Where the time went, slowest first, summed by what was walked.
            by (c.reduce (fn [by [what took]]
                           (c.update by what #(+ (or $ 0) took)))
                         {} timings)
            parts (c.sort-by #(. $ 2) #(c.compare $2 $1) (c.items by))]
        ((if (> ms scan.slow-ms) log.wf log.df) "%d hints from %d elements in %.0f ms (%s)"
                                                (length result) budget.visited
                                                ms
                                                (str.join ", "
                                                          (c.map (fn [[what
                                                                       took]]
                                                                   (string.format "%s %.0f"
                                                                                  what
                                                                                  (/ took
                                                                                     1e6)))
                                                                 (c.take 4
                                                                         parts)))))
      (scan.short-timeouts false)
      (values result {: fresh
                      :web-pids budget.web-pids
                      : web-hints
                      : scanned
                      : seen}))))

(fn scan.repick [seen ?pick ?chrome?]
  "The candidates `collect-candidates` would find with ?PICK and ?CHROME?,
  taken from SEEN, what an earlier walk showed, without walking again. Nil
  when that walk left out the menu bar and the Dock, and they are wanted."
  (let [chrome? (or (not ?pick) ?chrome?)
        pick? (or ?pick clickable?)]
    (when (or seen.chrome (not chrome?))
      (let [acc []]
        (doseq [e (if chrome? (c.concat seen.roots seen.chrome) seen.roots)]
               (when (or e.keep?
                         (pick? e.element e.role e.subrole e.in-row? e.web?
                                e.parent-role))
                 ;; A copy, as labels are set on candidates.
                 (c.conj! acc (c.assoc e :label nil))))
        (dedupe acc)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Text, for copying a range of it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn param [element name value]
  "Read a parameterized AX attribute, nil if the element has gone stale."
  (let [(ok result) (pcall #(: element :parameterizedAttributeValue name value))]
    (when ok result)))

(fn string-value [element ?name]
  (let [value (attr element (or ?name :AXValue))]
    (when (and (= (type value) :string) (value:find "%S"))
      value)))

(fn text-target? [element role subrole _ in-web?]
  "Text on a web page, links included, and native labels and text fields."
  (if in-web?
      (or (= role :AXLink) (and (= role :AXStaticText) (string-value element)
                                true))
      (and (or (= role :AXStaticText) (= role :AXTextField)
               (= role :AXTextArea))
           (not= subrole :AXSecureTextField) (string-value element) true)))

;; Web text this tall may wrap; it is split into lines, each labelled.
(local single-line-height 30)
(local max-lines 200)

(fn chromium-web? [web]
  (not= nil (attr web :ChromeAXNodeId)))

(fn marker-order [web]
  "A function telling whether text marker A comes before B in WEB, or at it.
  WebKit numbers its markers through the page; Chromium's numbers count from
  the start of the element a marker is in, so there it asks which of the two
  starts the range they make."
  (if (chromium-web? web)
      (fn [a b]
        (or (= a b)
            (let [range (param web :AXTextMarkerRangeForUnorderedTextMarkers
                               [a b])]
              (and range (= (: range :startMarker) a)))))
      (fn [a b]
        (let [i (param web :AXIndexForTextMarker a)
              j (param web :AXIndexForTextMarker b)]
          (and i j (<= i j))))))

(fn char-bounds [web from to]
  "The bounds of the character between markers FROM and TO. Chromium gives
  the whole page's when the two are in different elements, as at the end of
  one, so then the element's own are asked for."
  (let [bounds (param web :AXBoundsForTextMarkerRange
                      (hs.axuielement.axtextmarker.newRange from to))]
    (if (and bounds (< bounds.w 200) (< bounds.h 200))
        bounds
        (let [element (param web :AXUIElementForTextMarker from)
              offset (param web :AXIndexForTextMarker from)]
          (or (and element offset
                   (param element :AXBoundsForRange
                          {:location offset :length 1})) bounds)))))

(fn chromium-string [web from to]
  "The text from marker FROM to TO in WEB, a Chromium page. Chromium leaves
  out the line breaks between blocks, where a step from a character to the
  next takes in no text, so one goes wherever such a step goes down a line."
  (let [before? (marker-order web)
        ;; A transient: a page's text can take thousands of steps.
        parts []]
    (loop [marker from last nil gap? false n 1]
          (when (and marker (<= n 20000) (not (before? to marker)))
            (let [next (param web :AXNextTextMarkerForTextMarker marker)
                  text (and next (not= next marker)
                            (param web :AXStringForTextMarkerRange
                                   (hs.axuielement.axtextmarker.newRange marker
                                                                         next)))]
              (if (= text "") (recur next last true (+ n 1)) text
                  (do
                    (when (and gap? last (not (: (. last 3) :find "\n$")))
                      (let [a (char-bounds web (. last 1) (. last 2))
                            b (char-bounds web marker next)]
                        (when (and a b (>= b.y (+ a.y (/ a.h 2))))
                          (c.conj! parts "\n"))))
                    (c.conj! parts text)
                    (recur next [marker next text] false (+ n 1)))))))
    (table.concat parts)))

(fn text-lines [cand ?limit]
  "Web text candidate C as one candidate per line on screen, each with the
  text markers of its start and end, looking at no more than ?LIMIT lines. A
  text's first line can start halfway along the line, after a link, say, so it
  is labelled where it starts."
  (let [web cand.web?
        range (param web :AXTextMarkerRangeForUIElement cand.element)
        start (and range (: range :startMarker))
        end (and range (: range :endMarker))
        before? (marker-order web)
        full (attr cand.element :AXFrame)
        line-candidate (fn [frame from to]
                         {:element cand.element
                          :role cand.role
                          : frame
                          :window cand.window
                          :web? web
                          :start from
                          :end to})]
    (if (not end) [] (or (not full) (<= full.h single-line-height))
        [(line-candidate cand.frame start end)]
        (let [lines []]
          (loop [i 1 marker start previous nil]
                (when (and marker (<= i (or ?limit max-lines)))
                  (let [line (param web :AXLineTextMarkerRangeForTextMarker
                                    marker)
                        line-end (and line (: line :endMarker))]
                    (when (not (or (not line-end)
                                   (and previous (before? line-end previous))))
                      (let [last? (before? end line-end)
                            from (if (= i 1) start (: line :startMarker))
                            to (if last? end line-end)
                            bounds (param web :AXBoundsForTextMarkerRange
                                          (hs.axuielement.axtextmarker.newRange from
                                                                                to))
                            shown (and bounds (intersection bounds cand.frame))]
                        (when (shown-enough? shown bounds)
                          (c.conj! lines (line-candidate shown from to)))
                        (recur (+ i 1)
                               (when (not last?)
                                 (param web :AXNextTextMarkerForTextMarker
                                        line-end))
                               line-end))))))
          lines))))

(fn text-candidates [?seen]
  "The text on screen: web text a line at a time, other text an element at a
  time. Taken from ?SEEN, what a walk showed (see `scan.repick`), if given."
  (let [candidates (or (-?> ?seen (scan.repick text-target?))
                       (collect-candidates text-target?))]
    (dedupe (c.mapcat #(if $.web? (text-lines $) [$]) candidates))))

(fn drag-target? [element role subrole in-row? in-web?]
  "What can be clicked, text, which may be a draggable item's or a drop zone's,
  and images, unless they are in a row, which is labelled already. Named lists
  are drop zones too, such as the days of Calendar's month view."
  (or (clickable? element role subrole in-row?)
      (and (not in-row?)
           (or (text-target? element role subrole in-row? in-web?)
               (= role :AXImage)
               (and (= role :AXList) (string-value element :AXTitle) true)))))

(local drop-strip 24)

(fn drag-candidates [?seen]
  "What can be dragged or dropped on. Web text is labelled where it starts,
  not at the left of the paragraph it wraps in, so is dragged from there. A
  list, such as a day of Calendar's month view, is labelled and dropped on
  along its bottom, below what it holds, where there is usually room. Taken
  from ?SEEN, what a walk showed (see `scan.repick`), if given."
  (let [candidates (or (-?> ?seen (scan.repick drag-target? true))
                       (collect-candidates drag-target? true))]
    (dedupe (c.map (fn [cand]
                     (let [line (and cand.web? (= cand.role :AXStaticText)
                                     (c.first (text-lines cand 1)))
                           f cand.frame]
                       (if line (c.assoc cand :frame line.frame)
                           (and (= cand.role :AXList) (> f.h (* 2 drop-strip)))
                           (c.assoc cand :frame
                                    {:x f.x
                                     :y (- (+ f.y f.h) drop-strip)
                                     :w f.w
                                     :h drop-strip})
                           cand))) candidates))))

(fn copy-text [text]
  (if (and text (text:find "%S"))
      (do
        (hs.pasteboard.setContents text)
        (minibuffer.message (let [line (: (text:gsub "%s+" " ") :match
                                          "^%s*(.-)%s*$")]
                              (.. "Copied "
                                  (if (> (utf8.len line) 60)
                                      (.. (line:sub 1
                                                    (- (utf8.offset line 60) 1))
                                          "…")
                                      line)))))
      (minibuffer.message "No text to copy")))

(fn select-text [a b hints]
  "Select the text from the start of A to the end of B, whichever comes
  first, and copy it. Web text is selected in the page, so Shift with the
  arrow keys can still adjust the end; other text, which can't be selected
  this way, is copied from A through B in HINTS order. Chromium ignores
  selections set this way, so there the text is only copied."
  (let [web a.web?]
    (if (and web a.start b.start (= web b.web?))
        (let [chromium? (chromium-web? web)
              (first last) (if ((marker-order web) a.start b.start)
                               (values a b)
                               (values b a))
              ;; Markers from AXTextMarkerRangeForUIElement read fine, but
              ;; selecting them can land a few characters off, past a link,
              ;; say; markers made from character indices select exactly.
              remake #(let [i (and (not chromium?)
                                   (param web :AXIndexForTextMarker $))]
                        (or (and i (param web :AXTextMarkerForIndex i)) $))
              range (hs.axuielement.axtextmarker.newRange (remake first.start)
                                                          (remake last.end))]
          (when (not chromium?)
            ;; Focused, the page shows the selection as active, and takes keys.
            (pcall #(: web :setAttributeValue :AXFocused true))
            (pcall #(: web :setAttributeValue :AXSelectedTextMarkerRange range)))
          (copy-text (if chromium?
                         (chromium-string web first.start last.end)
                         (param web :AXStringForTextMarkerRange range))))
        (let [position (fn [hint]
                         (c.index-of #(= $ hint) hints))
              i (or (position a) 0)
              j (or (position b) i)]
          (copy-text (str.join "\n"
                               (c.map #(or (string-value $.element)
                                           (attr $.element :AXTitle))
                                      (c.subvec hints (math.min i j)
                                                (+ (math.max i j) 1)))))))))

(fn deselect-web [web]
  "Collapse WEB's selection to where it ends. True if text was selected.
  Chromium ignores selections set this way, so it is left alone."
  (let [range (and (not (chromium-web? web))
                   (attr web :AXSelectedTextMarkerRange))
        from (and range
                  (param web :AXIndexForTextMarker (: range :startMarker)))
        to (and range (param web :AXIndexForTextMarker (: range :endMarker)))
        marker (and from to (< from to) (param web :AXTextMarkerForIndex to))]
    (when marker
      (let [(ok) (pcall #(: web :setAttributeValue :AXSelectedTextMarkerRange
                            (hs.axuielement.axtextmarker.newRange marker marker)))]
        ok))))

(fn deselect-focused []
  "Collapse the selection of the focused text element, such as a text field,
  outside web pages. True if text was selected."
  (let [element (attr (hs.axuielement.systemWideElement) :AXFocusedUIElement)
        range (and element (not= (attr element :AXRole) :AXWebArea)
                   (attr element :AXSelectedTextRange))]
    (when (and range (> range.length 0))
      (let [(ok) (pcall #(: element :setAttributeValue :AXSelectedTextRange
                            {:location (+ range.location range.length)
                             :length 0}))]
        ok))))

(fn clear-selections [candidates]
  "Clear the text selected in the web pages among CANDIDATES and in the
  focused text element."
  (let [webs (c.reduce (fn [webs cand]
                         (if (or (not cand.web?) (c.includes? webs cand.web?))
                             webs
                             (c.conj webs cand.web?)))
                       [] candidates)
        cleared (+ (c.count (c.filter deselect-web webs))
                   (if (deselect-focused) 1 0))]
    (minibuffer.message (if (> cleared 0) "Selection cleared"
                            "Nothing selected"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Labels
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; make-labels is a port of Vimium's hintStrings (content_scripts/link_hints.js,
;; https://github.com/philc/vimium), under its MIT license:
;;
;;   Copyright (c) 2010 Phil Crosby, Ilya Sukhar.
;;
;;   Permission is hereby granted, free of charge, to any person obtaining a
;;   copy of this software and associated documentation files (the
;;   "Software"), to deal in the Software without restriction, including
;;   without limitation the rights to use, copy, modify, merge, publish,
;;   distribute, sublicense, and/or sell copies of the Software, and to permit
;;   persons to whom the Software is furnished to do so, subject to the
;;   following conditions:
;;
;;   The above copyright notice and this permission notice shall be included
;;   in all copies or substantial portions of the Software.
;;
;;   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
;;   OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN
;;   NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
;;   DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
;;   OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE
;;   USE OR OTHER DEALINGS IN THE SOFTWARE.

(fn make-labels [n ?chars]
  "N prefix-free labels as short as possible, using Vimium's scheme: keep
  expanding the oldest label by every character of ?CHARS (default
  `hint-chars`) until there are enough."
  (let [chars (c.seq (or ?chars hint-chars))
        ;; A transient queue: the labels from OFFSET on are the unexpanded.
        labels [""]]
    (loop [offset 1] (if (or (< (- (length labels) offset -1) n)
                             (= (length labels) 1))
                         (let [label (. labels offset)]
                           (doseq [ch chars] (c.conj! labels (.. ch label)))
                           (recur (+ offset 1)))
                         (->> (c.subvec labels (- offset 1) (+ offset n -1))
                              (c.sort)
                              (c.map #(: $ :reverse)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Actions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Elements that do the right thing on AXPress without moving the pointer.
;; Rows, cells, images and text inputs get a real click instead: AXPress is not
;; supported there, and a click places the caret where the user expects.
(local press-roles {:AXButton true
                    :AXLink true
                    :AXCheckBox true
                    :AXRadioButton true
                    :AXPopUpButton true
                    :AXMenuButton true
                    :AXDisclosureTriangle true
                    :AXMenuBarItem true
                    :AXMenuItem true
                    :AXDockItem true})

;; A press this long opens e.g. the menu of Safari's speaker button; released
;; much later (about a second), the menu closes again.
(local hold-time 0.5)
;; The timer that ends a long press, kept from the garbage collector.
(local release-timer (c.atom nil))

(fn click [point {: button : mods : count : hold}]
  "Post a synthetic click at POINT with exactly MODS held, regardless of the
  keys physically down, then put the pointer back. HOLD keeps the button down
  that many seconds, a long press."
  (let [saved (hs.mouse.absolutePosition)
        right? (= button :right)
        down-type (if right? types.rightMouseDown types.leftMouseDown)
        up-type (if right? types.rightMouseUp types.leftMouseUp)
        click-state hs.eventtap.event.properties.mouseEventClickState
        event (fn [type n]
                (doto (hs.eventtap.event.newMouseEvent type point (or mods []))
                  (: :setProperty click-state n)))
        restore #(hs.timer.doAfter 0.05 #(hs.mouse.absolutePosition saved))]
    (if hold
        (do
          (: (event down-type 1) :post)
          (c.reset! release-timer
                    (hs.timer.doAfter hold
                                      #(do
                                         (: (event up-type 1) :post)
                                         (c.reset! release-timer nil)
                                         (restore)))))
        (do
          (doseq [n (c.range 1 (+ (or count 1) 1))]
                 (: (event down-type n) :post) (hs.timer.usleep 15000)
                 (: (event up-type n) :post))
          (restore)))))

(fn press [element]
  (let [(ok result) (pcall #(: element :performAction :AXPress))]
    (and ok result)))

(local click-modifiers [:cmd :shift :alt :ctrl])

(fn held-modifiers [flags]
  (c.filter #(. flags $) click-modifiers))

;; Keys typed before a label's last key to do something other than click. The
;; last two pick two labels: what to drag and where to, or where the text to
;; copy starts and ends.
(local hint-actions {:r :right
                     :t :double
                     :h :hover
                     :v :caret
                     :g :drag
                     :y :copy})

(local action-names {:right "right click"
                     :double "double click"
                     :hold "press and hold"
                     :hover :hover
                     :drag :drag
                     :copy "copy text"
                     :caret :caret})

(local pair-actions {:drag true :copy true})

;; Defined with caret mode below; picking a text after v starts it.
(var caret-mode nil)

;; The timers of the drag under way, kept from the garbage collector.
(local drag-timers (c.atom []))

(fn drag [from to mods]
  "Drag from the middle of FROM to the middle of TO with MODS held, e.g. alt
  to copy a file, in small steps and with pauses: apps only start a drag once
  the pointer moves with the button down (selected text only after a pause,
  or the press starts a new selection), and targets only accept a drop once
  the pointer has lingered over them. Web text that can't be dragged gets
  selected instead, and stays selected (x clears it)."
  (let [saved (hs.mouse.absolutePosition)
        a (center from.frame)
        b (center to.frame)
        steps 12
        step-time 0.02
        pressed 0.3
        click-state hs.eventtap.event.properties.mouseEventClickState
        post (fn [type point]
               (: (doto (hs.eventtap.event.newMouseEvent type point mods)
                    (: :setProperty click-state 1)) :post))
        at (fn [delay f]
             (c.swap! drag-timers c.conj (hs.timer.doAfter delay f)))
        moved (+ pressed (* steps step-time))]
    (c.reset! drag-timers [])
    (hs.mouse.absolutePosition a)
    (at 0.05 #(post types.leftMouseDown a))
    (doseq [i (c.range 1 (+ steps 1))]
           (let [t (/ i steps)
                 p {:x (+ a.x (* t (- b.x a.x))) :y (+ a.y (* t (- b.y a.y)))}]
             (at (+ pressed (* i step-time)) #(post types.leftMouseDragged p))))
    (at (+ moved 0.1) #(post types.leftMouseDragged b))
    (at (+ moved 0.25) #(post types.leftMouseUp b))
    (at (+ moved 0.4) #(hs.mouse.absolutePosition saved))))

(fn perform [hint action flags]
  "Do ACTION (nil to click) on HINT with the modifiers in FLAGS held. A plain
  click on a button presses it through Accessibility instead."
  (let [point (center hint.frame)
        mods (held-modifiers flags)]
    (case action
      :caret
      (caret-mode hint)
      :hover
      (hs.mouse.absolutePosition point)
      ;; Nothing is there to click until the hidden menu bar shows again.
      (where _ hint.hidden-bar?)
      (press hint.element)
      :right
      (click point {:button :right : mods})
      :double
      (click point {:count 2 : mods})
      :hold
      (click point {:hold hold-time : mods})
      _
      (when (not (and (= (length mods) 0)
                      (or (. press-roles hint.role)
                          (. notification-subroles hint.subrole))
                      (press hint.element)))
        (click point {: mods})))))

(fn activate-hint [hint action flags]
  "Bring the hint's window forward first: a click on an inactive window often
  only activates it, and a pressed button should end up in front."
  (let [win hint.window
        focused (hs.window.focusedWindow)]
    (if (and win (not= action :hover)
             (not (and focused (= (: focused :id) (: win :id)))))
        (do
          (: win :focus)
          (hs.timer.doAfter 0.15 #(perform hint action flags)))
        (perform hint action flags))))

(fn activate-pair [from to action flags hints]
  "Drag FROM to TO, or copy the text from FROM to TO, bringing its window
  forward first so the selection can be adjusted from the keyboard. A drag
  leaves the windows as they are: the source's coming forward could cover the
  target."
  (if (= action :drag)
      (if (= from to)
          (minibuffer.message "Pick somewhere else to drop it")
          (drag from to (held-modifiers flags)))
      (let [win from.window
            focused (hs.window.focusedWindow)]
        (if (and win (not (and focused (= (: focused :id) (: win :id)))))
            (do
              (: win :focus)
              (hs.timer.doAfter 0.15 #(select-text from to hints)))
            (select-text from to hints)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Overlay
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The hint, scroll or caret mode session on screen, or nil: its labels, what
;; is typed, its canvases, event tap and timers. A session stays one table,
;; updated in place, for as long as it is up: timers it sets off tell whether
;; it still is by its identity.
(local session (c.atom nil))
;; Defined with scroll mode below; TAB in hint mode switches to it.
(var scroll-mode nil)

(local char-size
       (hs.drawing.getTextDrawingSize :M {:font font-name :size font-size}))

(fn label-rect [hint]
  "Small elements get a centred label, wide ones a label at their left edge."
  (let [w (+ (* (length hint.label) char-size.w) (* 2 pad-x))
        h (+ char-size.h (* 2 pad-y))
        f hint.frame
        x (if (< f.w (* 3 w)) (- (+ f.x (/ f.w 2)) (/ w 2)) (+ f.x 2))
        y (- (+ f.y (/ f.h 2)) (/ h 2))]
    {: x : y : w : h}))

;; Panels that stay above the hint canvases whatever their level, such as
;; macOS 26's crash report alert: its frosted glass would blur the labels.
(fn windows-above []
  "The frames of the windows the window server keeps above the hint canvases,
  whatever their level, such as macOS 26's crash alerts; nil until the
  canvases are on screen."
  (let [own hs.processInfo.processID
        windows (or (hs.window.list true) [])]
    (when-let [ours
               (c.index-of #(and (= $.kCGWindowOwnerPID own)
                                 (= $.kCGWindowLayer
                                    hs.canvas.windowLevels.overlay))
                           windows)]
              (->> (c.take ours windows)
                   ;; The pointer and screen-wide effects are drawn above everything.
                   (c.remove #(= $.kCGWindowOwnerName "Window Server"))
                   (c.map (fn [info]
                            (let [b info.kCGWindowBounds]
                              {:x b.X :y b.Y :w b.Width :h b.Height})))))))

(fn outside-labels [hints above]
  "Label rects for HINTS whose label would be drawn under a window in ABOVE,
  so it would be hidden or blurred: beside that window instead, left of it
  for elements in its left half, right of it otherwise, or the other side or
  below it if that runs off the screen, side by side where they would
  overlap."
  (let [gap 4
        place (fn [{: placed : taken &as acc} hint]
                (let [r (label-rect hint)
                      w (c.find-first #(intersection $ r) above)]
                  (if (not w)
                      acc
                      (let [screen (screen-frame w)
                            free? (fn [rect]
                                    (not (c.some #(and (< (math.abs (- $.y
                                                                       rect.y))
                                                          rect.h)
                                                       (< (math.abs (- $.x
                                                                       rect.x))
                                                          (math.max $.w rect.w)))
                                                 taken)))
                            fits? #(and (>= $.x screen.x)
                                        (<= (+ $.x $.w) (+ screen.x screen.w)))
                            left? (< (+ r.x (/ r.w 2)) (+ w.x (/ w.w 2)))
                            beside (fn [left?]
                                     (loop [rect
                                            {:x (if left? (- w.x gap r.w)
                                                    (+ w.x w.w gap))
                                             :y r.y
                                             :w r.w
                                             :h r.h}]
                                           (if (and (fits? rect)
                                                    (not (free? rect)))
                                               (recur (c.assoc rect :x
                                                               (if left?
                                                                   (- rect.x
                                                                      r.w gap)
                                                                   (+ rect.x
                                                                      r.w gap))))
                                               (when (fits? rect) rect))))
                            below (fn []
                                    (loop [rect
                                           {:x r.x
                                            :y (+ w.y w.h gap)
                                            :w r.w
                                            :h r.h}]
                                          (if (free? rect)
                                              rect
                                              (recur (c.assoc rect :x
                                                              (+ rect.x r.w gap))))))
                            rect (or (beside left?) (beside (not left?))
                                     (below))]
                        ;; The accumulator is the reduce's own: grown in place.
                        (c.assoc! placed hint rect)
                        (c.conj! taken rect)
                        acc))))]
    (. (c.reduce place {:placed (c.transient {}) :taken (c.transient [])} hints)
       :placed)))

;; MADE holds the label texts made so far, by label, how much of it is typed
;; and the colours: a transient, emptied once it grows large.
(local label-text (let [made (c.atom {:n 0})]
                    (fn label-text [label typed]
                      "LABEL with its TYPED start set apart, made once and reused: every
  key typed draws all the labels again."
                      (let [fg palette.fg
                            typed-fg palette.typed
                            key (.. label " " (length typed) " " (tostring fg)
                                    " " (tostring typed-fg))]
                        (or (. (c.deref made) key)
                            (let [plain (hs.styledtext.new label
                                                           {:font {:name font-name
                                                                   :size font-size}
                                                            :color {:hex fg}
                                                            :paragraphStyle {:alignment :center}})
                                  text (if (> (length typed) 0)
                                           (: plain :setStyle
                                              {:color {:hex typed-fg}} 1
                                              (length typed))
                                           plain)]
                              (when (> (. (c.deref made) :n) 4096)
                                (c.reset! made {:n 0}))
                              (let [cache (c.deref made)]
                                (c.assoc! cache key text)
                                (c.assoc! cache :n (+ cache.n 1)))
                              text))))))

(fn element-text [element]
  "Text describing ELEMENT and its first two levels of children, e.g. a Finder
  row's file name or a link's text, without repeats."
  ;; A transient, of the texts taken so far.
  (let [seen {}]
    (fn texts [e depth]
      (c.concat (c.keep (fn [name]
                          (let [value (attr e name)]
                            (when (and (= (type value) :string)
                                       (value:find "%S") (not (. seen value)))
                              (c.assoc! seen value true)
                              (value:sub 1 200))))
                        [:AXTitle :AXDescription :AXValue :AXHelp])
                ;; A menu bar item's menu would match everything inside it.
                (if (and (< depth 2) (not= (attr e :AXRole) :AXMenuBarItem))
                    (c.mapcat #(texts $ (+ depth 1))
                              (or (attr e :AXChildren) []))
                    [])))

    (str.join " " (texts element 0))))

(fn visible-hints []
  "Hints matching the typed label prefix."
  (let [state (c.deref session)]
    (c.filter #(str.starts-with? $.label state.typed) state.hints)))

;; The bindings HUD in the bottom right corner of the main screen. It is drawn
;; beneath the labels, so those of elements behind it stay readable.
(local hud {:palette theme.palette :font-size 13 :margin 12 :pad-x 12 :pad-y 8})

;; Whether the HUD is shown; `?` toggles it, and it stays so until toggled again.
(local hud-shown? (c.atom true))

(fn toggle-hud []
  (c.swap! hud-shown? #(not $)))

(fn hud-bindings [parked?]
  [[nil "On a label's last key:"]
   [:key :click]
   [:mods-key "click with those modifiers"]
   [nil "Before it, to act otherwise:"]
   [:r "right click" palette.right]
   [:t "double click" palette.double]
   [:h "hover, no click" palette.hover]
   [:H "press and hold" palette.hold]
   [:g "drag: pick what, then where to" palette.drag]
   [:y "copy text: pick its start, then end" palette.copy]
   [:v "caret: put a cursor on the text" palette.caret]
   [:P (if parked? "leave park" "park: stay after each action") palette.parked]
   [nil "Any time:"]
   [:DEL "delete a typed key, or the first pick"]
   [:x "clear the text selection"]
   [:SPC
    (if (?. (c.deref session) :voice) "back to keys"
        "voice: say a label's number")]
   ["a e k j" "voice: listen for any language, English, 한국어, 日本語"]
   ["/" "search by text"]
   [:TAB "scroll mode"]
   ["?" "hide this HUD"]
   ["ESC C-g" :cancel]])

(fn caret-bindings [visual]
  (let [moves [["h l" "previous / next character"]
               ["j k" "next / previous line"]
               ["0 $" "start / end of the line"]
               ["w b" "next / previous word"]
               ["e ge" "end of the word / previous word"]
               ["W B E gE" "the same, by words between blanks"]
               [") (" "next / previous sentence"]
               ["} {" "end / start of the paragraph"]
               ["]] [[" "next / previous heading"]
               ["][ []" "end of the section / previous one"]
               ["C-e C-y" "scroll a line down / up"]
               ["C-d C-u" "scroll half a page, the cursor along"]
               ["C-f C-b" "scroll a page down / up"]]
        modes (if visual
                  [[nil "On the selection:"]
                   [:y "copy it, and stop selecting"]
                   [:o "go to its other end"]
                   ["v V"
                    (if (= visual :char) "stop selecting / by lines"
                        "by characters / stop selecting")]
                   [:ESC "stop selecting"]]
                  [[nil "Select:"]
                   [:v "from this character"]
                   [:V "by lines, from this one"]])
        rest [[nil "Any time:"]
              ["?" "hide this HUD"]
              [(if visual "C-g q" "ESC C-g q") :leave]]]
    (c.concat moves modes rest)))

(fn scroll-bindings []
  [[nil "Type an area's label to pick it, then:"]
   ["h j k l" "scroll while held"]
   [:S-hjkl "scroll faster"]
   ["d u" "half a page down / up"]
   ["gg G" "top / bottom"]
   [:TAB "back to hints"]
   ["?" "hide this HUD"]
   ["ESC C-g q" :leave]])

(local hud-text (let [made (c.atom {:n 0})]
                  (fn hud-text [title-text title-color bindings]
                    "The HUD's text and its drawing size: TITLE-TEXT, then BINDINGS,
  [key description key-color] rows, where a row without a key is a subsection
  heading, with a blank line before it. Made once for each content and
  palette and reused, as every key typed draws the HUD again."
                    (let [{: fg : dim : key} hud.palette
                          cache-key (str.join "\t"
                                              (c.into-vec [title-text
                                                           title-color
                                                           fg
                                                           dim
                                                           key]
                                                          (c.mapcat #[(or (. $
                                                                             1)
                                                                          "")
                                                                      (. $ 2)
                                                                      (or (. $
                                                                             3)
                                                                          "")]
                                                                    bindings)))]
                      (or (. (c.deref made) cache-key)
                          (let [width (c.reduce #(math.max $1
                                                           (length (or (. $2 1)
                                                                       "")))
                                                0 bindings)
                                font {:name font-name :size hud.font-size}
                                styled #(hs.styledtext.new $1
                                                           {: font
                                                            :color {:hex $2}})
                                text (c.reduce (fn [text [k desc key-color]]
                                                 (if k
                                                     (.. text
                                                         (styled (.. "\n" k
                                                                     (string.rep " "
                                                                                 (- width
                                                                                    (length k)))
                                                                     "  ")
                                                                 (or key-color
                                                                     key))
                                                         (styled desc fg))
                                                     (.. text
                                                         (styled (.. "\n\n"
                                                                     desc)
                                                                 dim))))
                                               (styled title-text title-color)
                                               bindings)
                                made-text [text
                                           (hs.drawing.getTextDrawingSize text)]]
                            (when (> (. (c.deref made) :n) 64)
                              (c.reset! made {:n 0}))
                            (let [cache (c.deref made)]
                              (c.assoc! cache cache-key made-text)
                              (c.assoc! cache :n (+ cache.n 1)))
                            made-text))))))

(fn hud-elements [canvas-frame screen-frame title-text title-color bindings]
  "Canvas elements for a HUD listing BINDINGS in the bottom right corner of
  SCREEN-FRAME, the part of the screen CANVAS-FRAME covers below the menu bar."
  (let [[text size] (hud-text title-text title-color bindings)
        w (+ (math.ceil size.w) (* 2 hud.pad-x))
        h (+ (math.ceil size.h) (* 2 hud.pad-y))
        x (- (+ screen-frame.x screen-frame.w) canvas-frame.x w hud.margin)
        y (- (+ screen-frame.y screen-frame.h) canvas-frame.y h hud.margin)]
    [{:type :rectangle
      :frame {: x : y : w : h}
      :roundedRectRadii {:xRadius 8 :yRadius 8}
      :fillColor {:hex hud.palette.bg :alpha 0.92}
      :strokeColor {:hex hud.palette.border}
      :strokeWidth 1}
     {:type :text
      :frame {:x (+ x hud.pad-x)
              :y (+ y hud.pad-y)
              :w (- w (* 2 hud.pad-x))
              :h (- h (* 2 hud.pad-y))}
      : text}]))

(local language-setting :hints.voice.language)

(fn voice-language []
  "The language voice hints listen for: \"auto\" for whisper to tell."
  (or (hs.settings.get language-setting) :auto))

(fn hud-title []
  (let [state (c.deref session)]
    (.. (if state.parked? "Hints (parked)" :Hints)
        (if state.voice (.. " · voice, " (vh.language-label (voice-language)))
            "") (if state.action
                           (.. ": " (. action-names state.action)
                               (if (not state.from) ""
                                   (= state.action :drag) ", now where to"
                                   ", now where it ends"))
                           ""))))

(fn render []
  (let [state (c.deref session)
        visible (visible-hints)
        ;; Nothing is above canvases the window server doesn't list yet.
        outside (outside-labels visible
                                (or (when state.listed? (windows-above)) []))
        label-color (or (. palette state.action)
                        (if state.parked? palette.parked palette.bg))]
    (doseq [{: canvas : frame : screen} state.canvases]
           ;; The labels' look, set once on the canvas rather than on each
           ;; label: every attribute an element carries costs its conversion,
           ;; which is most of the drawing.
           (doto canvas
             (: :canvasDefaultFor :fillColor {:hex label-color})
             (: :canvasDefaultFor :strokeColor {:hex palette.border :alpha 0.6})
             (: :canvasDefaultFor :strokeWidth 1)
             (: :canvasDefaultFor :roundedRectRadii {:xRadius 3 :yRadius 3}))
           (let [hud-shown (if (and (c.deref hud-shown?)
                                    (= (: screen :id) state.hud-screen))
                               (hud-elements frame
                                             (which-key.bottom-frame screen)
                                             (hud-title)
                                             (or (. palette state.action)
                                                 (if state.parked?
                                                     palette.parked
                                                     hud.palette.key))
                                             (hud-bindings state.parked?))
                               [])
                 ;; The first of a pair of picks stays outlined until the second.
                 first-pick (if (and state.from
                                     (intersection state.from.frame frame))
                                (let [f state.from.frame]
                                  [{:type :rectangle
                                    :action :strokeAndFill
                                    :frame {:x (- f.x frame.x)
                                            :y (- f.y frame.y)
                                            :w f.w
                                            :h f.h}
                                    :roundedRectRadii {:xRadius 3 :yRadius 3}
                                    :fillColor {:hex label-color :alpha 0.2}
                                    :strokeColor {:hex label-color}
                                    :strokeWidth 3}])
                                [])
                 labels (c.mapcat (fn [hint]
                                    (let [r (or (. outside hint)
                                                (label-rect hint))]
                                      (if (inside? frame (center r))
                                          (let [local-frame {:x (- r.x frame.x)
                                                             :y (- r.y frame.y)
                                                             :w r.w
                                                             :h r.h}]
                                            [{:type :rectangle
                                              :frame local-frame}
                                             {:type :text
                                              :frame {:x local-frame.x
                                                      :y (+ local-frame.y pad-y)
                                                      :w local-frame.w
                                                      :h (- local-frame.h pad-y)}
                                              :text (label-text hint.label
                                                                state.typed)}])
                                          [])))
                                  visible)]
             (: canvas :replaceElements (c.concat hud-shown first-pick labels))))))

(fn make-canvases []
  (c.map (fn [screen]
           (let [frame (: screen :fullFrame)
                 canvas (hs.canvas.new frame)]
             (: canvas :level hs.canvas.windowLevels.overlay)
             (: canvas :behavior [:canJoinAllSpaces :transient])
             (: canvas :show)
             {: canvas : frame : screen})) (hs.screen.allScreens)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Input
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn hide-hints []
  "Leave hint, scroll or caret mode."
  (when-let [state (c.deref session)]
            (when state.voice
              ((. (require :voice) :cancel-hearing)))
            (doseq [{: canvas} state.canvases]
                   ((. (require :lib.canvas) :release) canvas))
            ;; Hammerspoon keeps a timer's or tap's callback until the timer
            ;; itself is collected, and these callbacks close over the
            ;; session: unless the session lets go of them, the cycle keeps it
            ;; alive, full-screen canvases and all.
            (doseq [k
                    [:tap
                     :guard
                     :restack
                     :rescanner
                     :scroller
                     :follower
                     :revealer]]
                   (when-let [v (. state k)] (: v :stop) (tset state k nil)))
            (c.reset! session nil) nil))

(fn label! [candidates]
  "Label CANDIDATES, in place: they are fresh from a scan, or the session's,
  relabelled."
  (let [n (length candidates)
        labels (if (?. (c.deref session) :voice)
                   (c.map tostring (c.range 1 (+ n 1)))
                   (make-labels n))]
    (doseq [[cand label] (c.map #[$1 $2] candidates labels)]
           (c.assoc! cand :label label))))

(local refresh-delay 0.3)

(fn hint-set [action]
  (case action
    :copy :text
    :caret :text
    :drag :drag
    _ :click))

(fn candidates-for [action]
  "What ACTION labels: text to copy, things to drag, or what can be clicked.
  Each set is picked from what the session's walk showed, once."
  (let [state (c.deref session)
        kind (hint-set action)
        seen (?. state :seen)
        pick (?. state :pick)
        found (or (?. state :picked kind)
                  (case kind
                    :text (text-candidates seen)
                    :drag (drag-candidates seen)
                    _ (or (-?> seen (scan.repick pick))
                          (collect-candidates pick))))]
    (when (?. state :picked)
      (c.assoc! state.picked kind found))
    found))

(fn refresh [shown]
  "Relabel what is on screen now that an action may have changed it, unless
  the next label is already being typed, or its first pick made."
  (let [state (c.deref session)]
    (when (and (= state shown) (= state.typed "") (not state.from))
      (let [(clickable info) (collect-candidates state.pick)]
        ;; The other sets are picked again from what this walk showed.
        (c.assoc! state :seen info.seen)
        (c.assoc! state :scanned info.scanned)
        (c.assoc! state :picked {:click clickable})
        (let [candidates (candidates-for state.action)]
          (if (= (length candidates) 0)
              (hide-hints)
              (do
                (label! candidates)
                (c.assoc! state :hints candidates)
                (render))))))))

(fn type-char [char flags]
  (let [state (c.deref session)
        previous state.typed]
    (c.assoc! state :typed (.. previous char))
    (let [hints (visible-hints)]
      (if (= (length hints) 0) (c.assoc! state :typed previous)
          (and (= (length hints) 1) (= (. hints 1 :label) state.typed))
          (let [hint (. hints 1)
                action state.action
                from state.from
                all state.hints
                act (if (not (. pair-actions action))
                        #(activate-hint hint action flags)
                        #(activate-pair from hint action flags all))]
            (if (and (. pair-actions action) (not from))
                ;; The first of two picks: keep the labels up for the second.
                (do
                  (c.assoc! state :from hint)
                  (c.assoc! state :typed "")
                  (render))
                state.parked?
                (let [shown state]
                  (c.assoc! state :typed "")
                  (c.assoc! state :action nil)
                  (c.assoc! state :from nil)
                  (render)
                  (act)
                  ;; A drag takes a while; relabel once it is over.
                  (hs.timer.doAfter (if (= action :drag) 1 refresh-delay)
                                    #(refresh shown)))
                (do
                  (hide-hints)
                  (act)))) (render)))))

(fn set-action [action]
  "Make ACTION pending, or none if it already is. Copying text labels the
  text on screen instead of what can be clicked, line by line; dragging labels
  text and images too."
  (let [state (c.deref session)
        previous state.action
        next (when (not= previous action) action)
        hints (when (not= (hint-set previous) (hint-set next))
                (candidates-for next))]
    (if (and hints (= (length hints) 0))
        (minibuffer.message (if (= next :copy) "No text found"
                                "Nothing to click"))
        (do
          (when hints
            (label! hints)
            (c.assoc! state :hints hints))
          (c.assoc! state :action next)
          (c.assoc! state :from nil)
          (c.assoc! state :typed "")))
    (render)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Voice
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Labels become numbers, which whisper hears far better than letters, and
;; voice.fnl's `hear' listens for one (lib/voice-hints reads it).

(var listen nil)
;; `show-voice-hints' asks for voice once the hints are up.
(local voice-next? (c.atom false))

(fn pick [hint action flags]
  "Do ACTION on HINT as if its label had been typed: the first of two picks,
another pick while parked, or the last."
  (let [state (c.deref session)
        all state.hints
        from state.from]
    (if (and (. pair-actions action) (not from))
        (do
          (c.assoc! state :from hint)
          (c.assoc! state :typed "")
          (render)
          (when state.voice (listen)))
        (let [act (if (. pair-actions action)
                      #(activate-pair from hint action flags all)
                      #(activate-hint hint action flags))]
          (if state.parked?
              (let [shown state]
                (c.assoc! state :typed "")
                (c.assoc! state :action nil)
                (c.assoc! state :from nil)
                (render)
                (act)
                (hs.timer.doAfter (if (= action :drag) 1 refresh-delay)
                                  #(do
                                     (refresh shown)
                                     (let [now (c.deref session)]
                                       (when (and (= now shown) now.voice)
                                         (listen))))))
              (do
                (hide-hints)
                (act)))))))

(fn accept-typed [flags]
  "RET picks the number typed, when it's also the start of others."
  (let [state (c.deref session)]
    (when-let [hint (c.find-first #(= $.label state.typed) state.hints)]
              (pick hint state.action flags))))

(fn say-again [text]
  (minibuffer.message text)
  (listen))

(fn quoted [text]
  "TEXT quoted, cut short: whisper can make up a screenful."
  (let [n (utf8.len text)
        cut (if (and n (> n 40)) (.. (text:sub 1 (- (utf8.offset text 41) 1))
                                     "…")
                text)]
    (.. "“" cut "”")))

(fn hint-texts []
  "The text each hint shows, read once and kept on the hint."
  (c.map (fn [h]
           (when (not h.text)
             (c.assoc! h :text (or (element-text h.element) "")))
           h.text) (. (c.deref session) :hints)))

(fn heard-name [name action retry]
  "Pick what shows NAME, or narrow the labels down to the candidates; if
nothing does, RETRY."
  (let [state (c.deref session)
        hints state.hints
        texts (hint-texts)
        found (c.map #(. hints $) (vh.match-name name texts))]
    (case (length found)
      0 (retry)
      1 (pick (. found 1) action {})
      n (do
          (label! found)
          (c.assoc! state :hints found)
          (c.assoc! state :typed "")
          (render)
          (say-again (.. n " things say " (quoted name) ": say a number"))))))

(fn set-voice-language [lang]
  "Listen for LANG from now on, starting over if listening."
  (hs.settings.set language-setting lang)
  (minibuffer.message (.. "Voice: listening for " (vh.language-label lang)))
  (when (?. (c.deref session) :voice)
    ((. (require :voice) :cancel-hearing))
    (render)
    (listen)))

(fn digits [s]
  (table.concat (icollect [d (s:gmatch "%d")] d)))

(fn heard [shown ear text why again ?tries ?first]
  "What to do with TEXT, heard by EAR while SHOWN. Whisper is told to make out
the language for itself, but a short word can come out in the wrong one, or
spelt in English (다운로드 as \"Download\"); if nothing matches, it's heard
AGAIN in each other language in turn. (Whisper told the names on screen makes
them up from noise.)"
  (let [state (c.deref session)]
    (when (and (= state shown) state.voice (= state.ear ear))
      (let [tries (or ?tries (if (= (voice-language) :auto)
                                 (c.remove #(. {:auto true :en true} $)
                                           ((. (require :voice) :languages)))
                                 []))
            first (or ?first text)
            r (vh.parse text)
            action (if (and r r.action (not= r.action :click)) r.action
                       state.action)
            retry (fn [message]
                    (if (and again (> (length tries) 0))
                        (let [[lang & more] tries]
                          (again lang (vh.prompt lang)
                                 #(heard shown ear $1 nil again more first)))
                        (say-again message)))]
        (if why
            (do
              (c.assoc! state :voice nil)
              (label! state.hints)
              (render)
              (when (= why :timeout)
                (minibuffer.message "Voice: nothing heard; back to keys")))
            ;; Heard again, whisper told a language it isn't can make up a
            ;; number from the prompt: a number counts only if the first
            ;; hearing had nothing, or the same digits (\"2. 9번\" for 29).
            (and ?tries
                 (not (and r
                           (or r.name r.cancel r.stop
                               (and r.number
                                    (or (not (first:find "%S"))
                                        (= (digits first) (tostring r.number))))))))
            (retry (if (and first (first:find "%S"))
                       (.. "Didn't catch that: " (quoted first))
                       "Didn't catch that"))
            (not r)
            (retry (if (and first (first:find "%S"))
                       (.. "Didn't catch that: " (quoted first))
                       "Didn't catch that"))
            r.cancel
            (hide-hints)
            r.language
            (set-voice-language r.language)
            r.stop
            (do
              (c.assoc! state :voice nil)
              (c.assoc! state :typed "")
              (label! state.hints)
              (render)
              (minibuffer.message "Voice off: type a label"))
            r.number
            (let [label (tostring r.number)]
              (if-let [hint (c.find-first #(= $.label label) state.hints)]
                      (pick hint action {})
                      (say-again (.. "No " label " on screen"))))
            r.name
            (heard-name r.name action
                        #(retry (.. "Nothing on screen says " (quoted first))))
            ;; An action alone, \"right click\": the number comes next.
            (do
              (when (not= r.action :click) (set-action r.action))
              (listen)))))))

(set listen
     (fn []
       (let [state (c.deref session)
             shown state
             ear {}
             voice (require :voice)
             lang (voice-language)
             result (voice.hear {:hint (vh.hint (if (= lang :auto)
                                                    (voice.language)
                                                    lang))
                                 :language lang
                                 :prompt (vh.prompt lang)}
                                #(heard shown ear $1 $2 $3))]
         (c.assoc! state :ear ear)
         (when (result:match "^error:")
           (c.assoc! state :voice nil)
           (label! state.hints)
           (render)
           (minibuffer.message (.. "Voice: " (result:gsub "^error: " "")))))))

(fn toggle-voice []
  "Switch the labels to numbers and listen for one, or back to keys."
  (let [state (c.deref session)]
    (if state.voice
        (do
          ((. (require :voice) :cancel-hearing))
          (c.assoc! state :voice nil)
          (c.assoc! state :typed "")
          (label! state.hints)
          (render))
        (not ((. (require :voice) :enabled)))
        (minibuffer.message "Voice isn't set up on this machine")
        (do
          (c.assoc! state :voice true)
          (c.assoc! state :typed "")
          (label! state.hints)
          (render)
          (listen)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Search (Shortcat style, in the minibuffer)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn annotation [...]
  (let [parts (table.pack ...)]
    (str.join "  " (c.keep #(let [part (. parts $)]
                              (when (and part (not= part "")) part))
                           (c.range 1 (+ parts.n 1))))))

(fn app-name-for [element names]
  "Name of the app owning ELEMENT, cached in NAMES by pid."
  (let [(ok pid) (pcall #(: element :pid))]
    (when ok
      (when (= (. names pid) nil)
        (let [app (hs.application.applicationForPID pid)]
          (c.assoc! names pid (or (and app (: app :name)) false))))
      (or (. names pid) nil))))

(fn element-candidates [names]
  (let [hints (collect-candidates)]
    (c.map (fn [hint]
             (let [text (element-text hint.element)
                   role (or (attr hint.element :AXRoleDescription) hint.role)]
               {:text (if (= text "") role text)
                :annotation (annotation role (app-name-for hint.element names))
                :kind :element
                : hint})) hints)))

(fn shortcut [item]
  "A menu item's key equivalent in Emacs notation, e.g. s-S for Cmd-Shift-S."
  (let [char (attr item :AXMenuItemCmdChar)
        flags (or (attr item :AXMenuItemCmdModifiers) 0)
        mods (cond-> (c.keep (fn [[bit mod]]
                               (when (not= 0 (band flags bit)) mod))
                             [[4 :ctrl] [2 :alt] [1 :shift]])
                     (= 0 (band flags 8)) (c.conj :cmd))]
    (when (and (= (type char) :string) (char:match "^%S$"))
      (which-key.emacs-key mods
                           (if (c.includes? mods :shift)
                               char
                               (char:lower))))))

(fn menu-candidates [app]
  "Enabled items of APP's menus, closed ones included, as File › Save As…"
  (let [app-name (: app :name)]
    (fn walk [menu path depth]
      (c.mapcat (fn [item]
                  (let [title (attr item :AXTitle)]
                    (if (and (= (type title) :string) (not= title "")
                             (not= title :Services))
                        (let [label (.. path " › " title)
                              submenu (. (or (attr item :AXChildren) []) 1)]
                          (if submenu
                              (if (< depth 4) (walk submenu label (+ depth 1))
                                  [])
                              (attr item :AXEnabled)
                              [{:text label
                                :annotation (annotation (shortcut item)
                                                        "menu item" app-name)
                                :kind :menu
                                :element item}]
                              []))
                        []))) (or (attr menu :AXChildren) [])))

    (let [bar (attr (hs.axuielement.applicationElement app) :AXMenuBar)]
      (c.mapcat (fn [top]
                  (if-let [submenu (. (or (attr top :AXChildren) []) 1)]
                          (walk submenu (or (attr top :AXTitle) "") 1) []))
                (or (and bar (attr bar :AXChildren)) [])))))

(fn window-candidates []
  (c.map (fn [win]
           (let [app (: win :application)
                 app-name (or (and app (: app :name)) "")
                 title (or (: win :title) "")]
             {:text (if (= title "") app-name title)
              :annotation (annotation :window app-name)
              :kind :window
              : win})) (ordered-windows)))

(fn search-candidates []
  (let [names {}
        front (hs.application.frontmostApplication)]
    (c.concat (element-candidates names) (window-candidates)
              (if front (menu-candidates front) []))))

;; The search's outline canvases, while it is open; hs objects.
(local search-canvases (c.atom nil))

(fn hide-search-overlay []
  (when-let [canvases (c.deref search-canvases)]
            (doseq [{: canvas} canvases]
                   ((. (require :lib.canvas) :release) canvas))
            (c.reset! search-canvases nil)))

(local max-outlines 200)

(fn outline [rect frame selected?]
  {:type :rectangle
   :frame {:x (- rect.x frame.x) :y (- rect.y frame.y) :w rect.w :h rect.h}
   :roundedRectRadii {:xRadius 3 :yRadius 3}
   :fillColor {:hex palette.bg :alpha (if selected? 0.3 0)}
   :strokeColor {:hex palette.bg :alpha (if selected? 1 0.8)}
   :strokeWidth (if selected? 4 2)})

(fn render-search [matches selected input]
  "Outline the on-screen matches once something is typed, and the selection."
  (when-let [canvases (c.deref search-canvases)]
            (let [rects (c.concat (if (not= input "")
                                      (c.keep (fn [cand]
                                                (when (and (= cand.kind
                                                              :element)
                                                           (not= cand selected))
                                                  [cand.hint.frame false]))
                                              (c.take max-outlines matches))
                                      [])
                                  (case (?. selected :kind)
                                    :element [[selected.hint.frame true]]
                                    :window [[(: selected.win :frame) true]]
                                    _ []))]
              (doseq [{: canvas : frame} canvases]
                     (let [elements (c.keep (fn [[rect selected?]]
                                              (when (intersection rect frame)
                                                (outline rect frame selected?)))
                                            rects)]
                       ;; replaceElements rejects an empty list.
                       (while (> (length canvas) 0) (: canvas :removeElement))
                       (when (> (length elements) 0)
                         (: canvas :replaceElements elements)))))))

(fn search-action [flags]
  "The action and modifiers RET with FLAGS stands for in `search`, which has
  no keys to spare for actions: S-RET right click, s-RET Cmd-click, C-RET
  double click, M-RET hover."
  (if flags.alt (values :hover {})
      flags.shift (values :right {})
      flags.cmd (values nil {:cmd true})
      flags.ctrl (values :double {})
      (values nil {})))

(fn accept-search [candidate input flags]
  (hide-search-overlay)
  (if (not candidate)
      (when (not= input "") (minibuffer.message (.. "No match for " input)))
      (= candidate.kind :element)
      (activate-hint candidate.hint (search-action flags))
      (= candidate.kind :menu)
      (when (not (press candidate.element))
        (minibuffer.message (.. "Could not choose " candidate.text)))
      (= candidate.kind :window)
      (: candidate.win :focus)))

(fn search []
  "Shortcat style search in the minibuffer: type part of the text of anything
  clickable on screen, a window title or a menu item of the frontmost app; RET
  acts on the selection, as `search-action` describes."
  (hide-hints)
  (hide-search-overlay)
  (c.reset! search-canvases (make-canvases))
  (minibuffer.completing-read "Click: " nil
                              {:on-accept accept-search
                               :on-cancel hide-search-overlay
                               :on-change render-search})
  ;; Let the minibuffer appear before the slower accessibility walk.
  (hs.timer.doAfter 0.01
                    #(when (minibuffer.active?)
                       (minibuffer.set-collection (search-candidates)))))

(local modifier-symbols [[:cmd "⌘"]
                         [:ctrl "⌃"]
                         [:alt "⌥"]
                         [:shift "⇧"]])

(fn hotkey? [key flags]
  "Whether KEY with the modifiers in FLAGS is a Hammerspoon hotkey."
  (and key (or flags.cmd flags.ctrl flags.alt)
       (let [idx (.. (str.join ""
                               (c.keep (fn [[m symbol]]
                                         (when (. flags m) symbol))
                                       modifier-symbols))
                     (key:upper))]
         (c.some #(= $.idx idx) (hs.hotkey.getHotkeys)))))

(fn on-key [event]
  "Type a label or an action key; any other key closes the hints and goes
  through, so e.g. Cmd-Tab still works. At the start of a label, a key bound as
  a Hammerspoon hotkey, e.g. Ctrl-Alt-SPC (search), goes through as well;
  past it, a modified label key is a modified click."
  (let [key (. hs.keycodes.map (: event :getKeyCode))
        flags (: event :getFlags)
        plain? (not (or flags.cmd flags.ctrl flags.alt flags.shift))
        autorepeat? (= 1
                       (: event :getProperty
                          hs.eventtap.event.properties.keyboardEventAutorepeat))
        state (c.deref session)]
    (if (or (= key :escape) (and flags.ctrl (= key :g)))
        (do
          (hide-hints) true)
        ;; The hotkey (Opt-SPC) again closes the hints, and so does Cmd-SPC;
        ;; while it is still held from opening them, its space auto-repeats
        ;; and is ignored. Ctrl-Opt-SPC (search) goes on below.
        (and (= key :space) (or flags.cmd (and flags.alt (not flags.ctrl))))
        (do
          (when (not autorepeat?) (hide-hints)) true)
        (and (= state.typed "") (hotkey? key flags))
        (do
          (hide-hints) false)
        (and (= key "/") flags.shift (not (or flags.cmd flags.ctrl flags.alt)))
        (do
          (toggle-hud)
          (render) true)
        (= key "/")
        (do
          (hide-hints)
          (search) true)
        (and plain? (= key :x))
        (do
          (clear-selections state.hints) true)
        (and plain? (= key :space))
        (do
          (when (not autorepeat?) (toggle-voice)) true)
        (and state.voice key (key:match "^%d$")
             (not (or flags.cmd flags.ctrl flags.alt)))
        (do
          (type-char key flags) true)
        (and state.voice (= key :return))
        (do
          (accept-typed flags) true)
        (and state.voice plain? (. {:a :auto :e :en :k :ko :j :ja} key))
        (do
          (set-voice-language (. {:a :auto :e :en :k :ko :j :ja} key))
          true)
        (and (= key :tab) (not (or flags.cmd flags.ctrl flags.alt)))
        (do
          (scroll-mode) true)
        (and plain? (. hint-actions key))
        (do
          (set-action (. hint-actions key)) true)
        (and (= key :h) flags.shift (not (or flags.cmd flags.ctrl flags.alt)))
        (do
          (set-action :hold) true)
        ;; p is a hint character, so Shift-P only parks between labels;
        ;; mid-label it is still a Shift-click.
        (and (= key :p) flags.shift (not flags.alt) (not flags.ctrl)
             (not flags.cmd) (= state.typed ""))
        (if state.parked?
            (do
              (hide-hints) true)
            (do
              (c.assoc! state :parked? true)
              (c.assoc! state :typed "")
              (render)
              true))
        (= key :delete)
        (do
          ;; With nothing typed, DEL takes back the first of two picks.
          (if (and (= state.typed "") state.from)
              (c.assoc! state :from nil)
              (c.assoc! state :typed (state.typed:sub 1 -2)))
          (render)
          true)
        (and key (= (length key) 1) (hint-chars:find key 1 true))
        (do
          (type-char key flags) true)
        (= key :space)
        true
        (do
          (hide-hints) false))))

(local rescan-interval 0.25)
;; Seconds to keep rescanning for web content after the hints show up.
(local rescan-seconds 5)

(fn settled? [fresh info previous]
  "Whether every newly woken app that may still be building web content has
  shown some and its web hints stayed the same since the PREVIOUS scan."
  (c.every? (fn [[pid asked?]]
              (if (or asked? (. info.web-pids pid))
                  (let [n (or (. info.web-hints pid) 0)]
                    (and (> n 0) (= n (or (. previous pid) 0))))
                  true)) fresh))

(fn scan.rescanning? [shown]
  "Whether SHOWN is still up, with nothing typed, labelling what to click."
  (and (= (c.deref session) shown) (= shown.typed "")
       (= (hint-set shown.action) :click)))

(fn rescan [shown]
  "Pick up web content that appears after the first walk woke it. Each app
  that was just woken and shows web content is rescanned until its web hints
  reach a fixpoint (some appeared and the next scan found the same). Returns
  whether to scan again."
  (c.assoc! shown :rescans (+ (or shown.rescans 0) 1))
  (let [(candidates info) (collect-candidates shown.pick nil scan.rescan-ns)
        previous shown.web-hints]
    (when (scan.rescanning? shown)
      (c.assoc! shown :fresh (c.merge shown.fresh info.fresh))
      (c.assoc! shown :web-hints info.web-hints)
      (c.assoc! shown :scanned info.scanned)
      (when (> (length candidates) (length shown.hints))
        (label! candidates)
        (c.assoc! shown :hints candidates)
        ;; The other sets are picked again from what this walk showed.
        (c.assoc! shown :seen info.seen)
        (c.assoc! shown :picked {:click candidates})
        (render))
      (not (settled? shown.fresh info previous)))))

(fn rescan-later [shown started delay]
  "Rescan SHOWN after DELAY, and again until it settles, a label is being
  typed, or RESCAN-SECONDS since STARTED are up. The next scan waits at least
  as long as the last one took, so Hammerspoon is free for keys half the time."
  (c.assoc! shown :rescanner
            (hs.timer.doAfter delay
                              #(when (scan.rescanning? shown)
                                 (let [t (now)
                                       again? (rescan shown)
                                       took (/ (- (now) t) 1e9)]
                                   (if (not again?)
                                       (log.df "Rescanned %d times"
                                               shown.rescans)
                                       (< (/ (- (now) started) 1e9)
                                          rescan-seconds)
                                       (rescan-later shown started
                                                     (math.max rescan-interval
                                                               took))
                                       (log.wf "Web content still changing after %d rescans: stopped"
                                               shown.rescans)))))))

(fn scan.secure? []
  "Whether a password field (or an app such as a terminal) has turned secure
  keyboard entry on, saying so: keys then go only to the app, never to hints."
  (when (hs.eventtap.isSecureInputEnabled)
    (minibuffer.message "Secure keyboard entry is on (a password field?): hints can't read keys")
    true))

(fn scan.present [candidates info pick ?picked]
  "Label CANDIDATES, found with PICK, and wait for a label to be typed. INFO
  is what `collect-candidates` gave with them; ?PICKED, the other sets of
  hints already picked from what it saw (see `candidates-for`)."
  (let [_ (label! candidates)
        shown {:hints candidates
               :scanned info.scanned
               :seen info.seen
               :picked (c.assoc (or ?picked {}) :click candidates)
               : pick
               :typed ""
               :canvases (make-canvases)
               :hud-screen (: (hs.screen.mainScreen) :id)
               :tap (hs.eventtap.new [types.keyDown] on-key)
               ;; Leave once keys stop reaching the hints.
               :guard (hs.timer.doEvery 0.5
                                        #(when (and (c.deref session)
                                                    (scan.secure?))
                                           (hide-hints)))}]
    (c.reset! session shown)
    ;; Taking keys first: Esc must close the labels whatever happens.
    (: shown.tap :start)
    (render)
    ;; The window server lists the canvases only once they are drawn.
    (c.assoc! shown :restack
              (hs.timer.doAfter 0.1
                                #(when (= (c.deref session) shown)
                                   (c.assoc! shown :listed? true)
                                   (render))))
    (when (c.deref voice-next?)
      (c.reset! voice-next? false)
      (toggle-voice))
    (when (next info.fresh)
      (c.assoc! shown :fresh info.fresh)
      (c.assoc! shown :web-hints info.web-hints)
      (rescan-later shown (now) rescan-interval))
    nil))

(fn show-hints [?pick ?none ?retried]
  "Label every clickable element on screen and wait for a label to be typed.
  ?PICK replaces `clickable?` (see `collect-candidates`); ?NONE is the message
  when nothing is found."
  (hide-hints)
  (let [pick (when (= (type ?pick) :function) ?pick)
        secure? (scan.secure?)
        (candidates info) (if secure? [] (collect-candidates pick))]
    (if secure?
        (c.reset! voice-next? false)
        (and (= (length candidates) 0) (next info.fresh) (not ?retried))
        ;; Web content just woken may take a moment to show up.
        (hs.timer.doAfter rescan-interval #(show-hints pick ?none true))
        (= (length candidates) 0)
        (do
          (c.reset! voice-next? false)
          (minibuffer.message (or ?none "No clickable elements found")))
        (scan.present candidates info pick))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scroll mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local scroll-step 14)
(local scroll-tick (/ 1 60))
(local fast-factor 4)
(local scroll-directions {:j [0 -1] :k [0 1] :h [1 0] :l [-1 0]})

(fn scroll-at [point dx dy]
  "Scroll events go to whatever is under their location, so the pointer
  never has to move. Flags are cleared, as Shift turns wheel scrolling
  horizontal in many apps."
  (let [event (hs.eventtap.event.newScrollEvent [dx dy] [] :pixel)]
    (: event :setFlags {})
    (: event :location point)
    (: event :post)))

;; Labels for scroll areas leave out the keys scroll mode uses.
(local scroll-label-chars :asfewrcmnpioty)
(local min-area {:w 80 :h 60})

(fn big-enough? [frame]
  (and frame (>= frame.w min-area.w) (>= frame.h min-area.h)))

(local web-panel-subroles
       {:AXLandmarkMain true
        :AXLandmarkNavigation true
        :AXLandmarkComplementary true})

(fn scroller-class? [class]
  (let [class (class:lower)]
    (or (class:match "^overflow%-auto$") (class:match "^overflow%-scroll$")
        (class:match "^overflow%-[xy]%-auto$")
        (class:match "^overflow%-[xy]%-scroll$") (class:match :scrollable)
        (class:match :scroller) (class:match "scroll%-container")
        (class:match "scroll%-area"))))

(fn scroll-area? [element role subrole _ in-web?]
  "Scroll areas, and in web content the panels that may scroll on their own:
  browsers expose an element with CSS overflow scrolling as a plain group, so
  landmarks and elements whose class names say they scroll stand in for them."
  (or (= role :AXScrollArea)
      (and in-web? (= role :AXGroup)
           (or (. web-panel-subroles subrole)
               (c.some scroller-class? (or (attr element :AXDOMClassList) []))))))

(fn distinct-areas [areas]
  "Drop web panels that scroll with their page, being taller than or not
  fully inside it, and landmarks too short to be a panel. Of nested areas,
  drop the outer if its center, where it is scrolled, lies in the inner."
  (let [pages (c.keep #(when (= $.role :AXScrollArea) (attr $.element :AXFrame))
                      areas)
        fits? (fn [a]
                (or (= a.role :AXScrollArea)
                    (let [frame (attr a.element :AXFrame)
                          slack {:x (+ frame.x 1)
                                 :y (+ frame.y 1)
                                 :w (- frame.w 2)
                                 :h (- frame.h 2)}]
                      (c.some #(and (contains? $ slack)
                                    (or (not (. web-panel-subroles a.subrole))
                                        (>= frame.h (* 0.4 $.h))))
                              pages))))
        ;; Each kept area with its position, from 1.
        kept (c.map-indexed #[(+ $1 1) $2] (c.filter fits? areas))]
    ;; Collected in tree order, an inner area comes after its outer one.
    (c.keep (fn [[i a]]
              (when (not (c.some (fn [[j b]]
                                   (and (not= i j) (contains? a.frame b.frame)
                                        (or (< i j)
                                            (not (contains? b.frame a.frame)))
                                        (inside? b.frame (center a.frame))))
                                 kept))
                a)) kept)))

(fn walk-scroll-areas []
  "Each panel and window on screen with its scroll areas, walked afresh."
  (scan.short-timeouts true)
  (let [budget {:visited 0 :deadline (+ (now) time-budget-ns)}
        clip (screen-clip)
        infos (or (hs.window.list true) [])
        (panels floating) (panel-roots infos clip)
        roots (c.concat panels (window-roots infos floating panels))
        scanned (c.map (fn [root]
                         (let [acc []]
                           (collect-tree root.element root acc budget
                                         scroll-area?)
                           [root acc])) roots)]
    (scan.short-timeouts false)
    scanned))

(fn scroll-areas [?scanned]
  "The visible parts of every scroll area on screen, in panels and in all
  windows, including web panels that scroll on their own: the focused
  window's first, then front to back, each window's largest first. A window
  exposing none, e.g. some Electron apps, is scrolled as a whole. ?SCANNED,
  the :scanned of `collect-candidates`, saves walking the screen again."
  (let [focused (hs.window.focusedWindow)
        focused-id (and focused (: focused :id))
        scanned (if ?scanned
                    (c.map (fn [[root acc]]
                             [root
                              (c.filter #(scroll-area? $.element $.role
                                                       $.subrole nil $.web?)
                                        acc)])
                           ?scanned)
                    (walk-scroll-areas))
        areas-of (fn [[root acc]]
                   (let [;; Fresh from the walk: given their window in place.
                         areas (->> (distinct-areas acc)
                                    (c.filter #(big-enough? $.frame))
                                    (c.map #(c.assoc! $ :window root.window))
                                    (#(doto $
                                        (table.sort #(> (* $1.frame.w
                                                           $1.frame.h)
                                                        (* $2.frame.w
                                                           $2.frame.h))))))
                         whole (when (and root.window (= (length areas) 0))
                                 (uncovered root.clip root.occluders))]
                     (cond-> areas (big-enough? whole)
                             (c.conj {:frame whole :window root.window}))))
        groups (c.reduce (fn [groups [root &as scan]]
                           (let [areas (areas-of scan)]
                             (if (and focused-id root.window
                                      (= (: root.window :id) focused-id))
                                 (c.concat [areas] groups)
                                 (c.conj groups areas))))
                         [] scanned)
        result (c.apply c.concat groups)]
    (c.map #(c.assoc $1 :label $2) result
           (make-labels (length result) scroll-label-chars))))

(fn render-scroll []
  (let [state (c.deref session)]
    (doseq [{: canvas : frame : screen} state.canvases]
           ;; A transient, fresh for each canvas.
           (let [elements (if (and (c.deref hud-shown?)
                                   (= (: screen :id) state.hud-screen))
                              (hud-elements frame
                                            (which-key.bottom-frame screen)
                                            :Scroll hud.palette.key
                                            (scroll-bindings))
                              [])]
             ;; Numbered from 1, as state.index is.
             (doseq [[i area]
                     (c.map-indexed #[(+ $1 1) $2] state.areas)
                     :let
                     [f
                      area.frame
                      local-frame
                      {:x (- f.x frame.x) :y (- f.y frame.y) :w f.w :h f.h}]
                     :when
                     (inside? frame (center f))]
                    (when (= i state.index)
                      (c.conj! elements
                               {:type :rectangle
                                :action :stroke
                                :frame {:x (+ local-frame.x 2)
                                        :y (+ local-frame.y 2)
                                        :w (- local-frame.w 4)
                                        :h (- local-frame.h 4)}
                                :roundedRectRadii {:xRadius 6 :yRadius 6}
                                :strokeColor {:hex palette.bg}
                                :strokeWidth 3}))
                    (when (and (> (length state.areas) 1)
                               (str.starts-with? area.label state.typed))
                      (let [w (+ (* (length area.label) char-size.w)
                                 (* 2 pad-x))
                            h (+ char-size.h (* 2 pad-y))
                            x (+ local-frame.x 8)
                            y (+ local-frame.y 8)]
                        (c.conj! elements
                                 {:type :rectangle
                                  :frame {: x : y : w : h}
                                  :roundedRectRadii {:xRadius 3 :yRadius 3}
                                  :fillColor {:hex palette.bg}
                                  :strokeColor {:hex palette.border :alpha 0.6}
                                  :strokeWidth 1})
                        (c.conj! elements
                                 {:type :text
                                  :frame {: x
                                          :y (+ y pad-y)
                                          : w
                                          :h (- h pad-y)}
                                  :text (label-text area.label state.typed)}))))
             (: canvas :replaceElements elements)))))

(fn stop-scrolling []
  (let [state (c.deref session)]
    (when state.scroller
      (: state.scroller :stop)
      (c.assoc! state :scroller nil)
      (c.assoc! state :scroll-key nil))))

(fn start-scrolling [key [dx dy] shift?]
  "Scroll smoothly until KEY is released. Shift, held at the start or pressed
  while scrolling, speeds it up."
  (stop-scrolling)
  (let [state (c.deref session)
        step (fn []
               (let [area (. state.areas state.index)
                     fast? (or shift?
                               (. (hs.eventtap.checkKeyboardModifiers) :shift))
                     speed (* scroll-step (if fast? fast-factor 1))]
                 (scroll-at (center area.frame) (* dx speed) (* dy speed))))]
    (step)
    (c.assoc! state :scrolled? true)
    (c.assoc! state :scroll-key key)
    (c.assoc! state :scroller (hs.timer.doEvery scroll-tick step))))

(fn scroll-by [dy]
  (let [state (c.deref session)]
    (c.assoc! state :scrolled? true)
    (scroll-at (center (. state.areas state.index :frame)) 0 dy)))

(fn select-area [index]
  (let [state (c.deref session)]
    (when (. state.areas index)
      (stop-scrolling)
      (c.assoc! state :index index)
      (c.assoc! state :typed "")
      (render-scroll))))

(fn type-area-char [char]
  "Narrow the area labels by CHAR; a complete label selects its area."
  (let [state (c.deref session)
        typed (.. state.typed char)
        ;; The indices, from 1, of the areas whose labels start so.
        matches (c.keep-indexed #(when (str.starts-with? $2.label typed)
                                   (+ $1 1))
                                state.areas)]
    (if (= (length matches) 0) (c.assoc! state :typed "")
        (and (= (length matches) 1)
             (= (. state.areas (. matches 1) :label) typed)) (select-area (. matches
                                                                                     1))
        (c.assoc! state :typed typed))
    (render-scroll)))

(fn scan.back-to-hints [state]
  "Leave scroll mode STATE for hints. Unless something was scrolled, they are
  the hints it was entered from, which needn't be looked for again."
  (let [previous state.previous
        hints (?. previous :picked :click)]
    (if (and hints (not state.scrolled?) (> (length hints) 0))
        (do
          (hide-hints)
          (scan.present hints {:scanned previous.scanned
                               :seen previous.seen
                               :fresh {}}
                        previous.pick previous.picked))
        (show-hints))))

(fn on-scroll-key-down [key flags pending-g?]
  (let [state (c.deref session)
        direction (. scroll-directions key)
        half-page (math.floor (/ (. state.areas state.index :frame :h) 2))]
    (if (or (= key :escape) (= key :q) (and flags.ctrl (= key :g)))
        (do
          (hide-hints) true)
        ;; Cmd keys leave and go through, and so does Opt-SPC, back to hints.
        flags.cmd
        (do
          (hide-hints) false)
        direction
        (do
          (start-scrolling key direction flags.shift) true)
        (= key :d)
        (do
          (scroll-by (- half-page)) true)
        (= key :u)
        (do
          (scroll-by half-page) true)
        (and (= key :g) flags.shift)
        (do
          (scroll-by -1e6) true)
        (= key :g)
        (do
          (if pending-g?
              (scroll-by 1e6)
              (c.assoc! state :pending-g true))
          true)
        (and (= key :tab) (not (or flags.ctrl flags.alt)))
        (do
          (scan.back-to-hints state) true)
        (and (= key "/") flags.shift (not (or flags.ctrl flags.alt)))
        (do
          (toggle-hud)
          (render-scroll) true)
        (and key (= (length key) 1) (not flags.shift)
             (scroll-label-chars:find key 1 true))
        (do
          (type-area-char key) true)
        (= key :delete)
        (do
          (c.assoc! state :typed (state.typed:sub 1 -2))
          (render-scroll)
          true)
        (do
          (hide-hints) false))))

(fn on-scroll-key [event]
  "h/j/k/l scroll while held, d/u by half a page, gg/G to the top/bottom,
  an area's label picks another area, TAB goes back to hints, ESC, C-g or q
  leaves. Other keys leave scroll mode and go through."
  (let [state (c.deref session)
        key (. hs.keycodes.map (: event :getKeyCode))
        direction (. scroll-directions key)
        autorepeat? (= 1
                       (: event :getProperty
                          hs.eventtap.event.properties.keyboardEventAutorepeat))]
    (if (= (: event :getType) types.keyUp)
        (do
          (when (= key state.scroll-key) (stop-scrolling))
          (not= direction nil))
        ;; The scroll timer already runs while h/j/k/l are held.
        (and direction autorepeat?)
        true
        (let [pending-g? state.pending-g]
          (c.assoc! state :pending-g false)
          (on-scroll-key-down key (: event :getFlags) pending-g?)))))

(set scroll-mode (fn []
                   "Scroll any scroll area on screen from the keyboard, starting with the
  focused window's largest."
                   (let [previous (c.deref session)
                         _ (hide-hints)
                         areas (scroll-areas (?. previous :scanned))]
                     (if (= (length areas) 0)
                         (minibuffer.message "Nothing to scroll")
                         (let [state {: areas
                                      ;; The hints left, shown again by TAB.
                                      :previous (when (?. previous :picked)
                                                  previous)
                                      :index 1
                                      :typed ""
                                      :hud-screen (: (hs.screen.mainScreen) :id)
                                      :canvases (make-canvases)
                                      :tap (hs.eventtap.new [types.keyDown
                                                             types.keyUp]
                                                            on-scroll-key)}]
                           (c.reset! session state)
                           (render-scroll)
                           (: state.tap :start))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Caret mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A cursor on a web page's text, Vimium style, kept as a character index into
;; the page's text: the web area's text markers are made from it whenever
;; needed, which is exact where markers from elements may not be. Chromium
;; numbers characters from the start of the element they are in instead, so
;; there the markers are stepped to one at a time from where the cursor
;; starts, numbered from it, and kept: a tape that grows either way as the
;; cursor goes.

(fn define-caret-mode []
  "Caret mode's definitions, in a function of their own: Lua allows a
  function at most 200 locals, and the module's main chunk has most of
  them."
  (local caret-scan-limit 400)
  (local caret-follow-interval 0.2)
  (local tape-limit 5000)

  (fn tape-extend [delta]
    "Step the tape a character further, forward for DELTA 1, back for -1;
    false at the page's end or start, where it is marked."
    (let [state (c.deref session)]
      (if (if (> delta 0) (>= state.hi state.text-end)
              (<= state.lo state.text-start))
          false
          (let [web state.web
                edge (if (> delta 0) state.hi state.lo)
                marker (. state.markers edge)
                next (param web
                            (if (> delta 0) :AXNextTextMarkerForTextMarker
                                :AXPreviousTextMarkerForTextMarker)
                            marker)
                ;; Past either end, Chromium gives a marker with no text.
                text (and next (not= next marker)
                          (param web :AXStringForTextMarkerRange
                                 (if (> delta 0)
                                     (hs.axuielement.axtextmarker.newRange marker
                                                                           next)
                                     (hs.axuielement.axtextmarker.newRange next
                                                                           marker))))
                i (+ edge delta)]
            (if text
                (do
                  (tset state.markers i next)
                  (tset state.texts (math.min edge i) text)
                  (if (> delta 0) (c.assoc! state :hi i) (c.assoc! state :lo i))
                  true)
                (do
                  (if (> delta 0) (c.assoc! state :text-end edge)
                      (c.assoc! state :text-start edge))
                  false))))))

  (fn tape-marker [i]
    "The marker before character I of the tape, stepping to it if need be."
    (let [state (c.deref session)]
      (when (<= (- state.lo tape-limit) i (+ state.hi tape-limit))
        (while (and (> i state.hi) (tape-extend 1)))
        (while (and (< i state.lo) (tape-extend -1)))
        (. state.markers i))))

  (fn tape-index [marker]
    "Where MARKER is on the tape, stepping to it if need be: the first of the
    tape's markers at or after it."
    (let [state (c.deref session)]
      (let [before? state.before?]
        (var steps 0)
        (while (and (not (before? marker (. state.markers state.hi)))
                    (< steps tape-limit) (tape-extend 1))
          (set steps (+ steps 1)))
        (while (and (not (before? (. state.markers state.lo) marker))
                    (< steps tape-limit) (tape-extend -1))
          (set steps (+ steps 1)))
        (when (and (before? marker (. state.markers state.hi))
                   (before? (. state.markers state.lo) marker))
          (var lo state.lo)
          (var hi state.hi)
          (while (< lo hi)
            (let [mid (math.floor (/ (+ lo hi) 2))]
              (if (before? marker (. state.markers mid))
                  (set hi mid)
                  (set lo (+ mid 1)))))
          ;; A line's boundary orders after the stepped marker at the same
          ;; place, which has the other affinity: no text between them.
          (let [previous (. state.markers (- lo 1))]
            (if (and previous (not (before? (. state.markers lo) marker))
                     (= ""
                        (param state.web :AXStringForTextMarkerRange
                               (hs.axuielement.axtextmarker.newRange previous
                                                                     marker))))
                (- lo 1)
                lo))))))

  (fn reset-tape [marker]
    "Start the tape afresh at MARKER, numbered 0, with the cursor on it."
    (let [state (c.deref session)]
      (c.assoc! state :markers {0 marker})
      (c.assoc! state :texts {})
      (c.assoc! state :lo 0)
      (c.assoc! state :hi 0)
      (c.assoc! state :text-start (- math.huge))
      (c.assoc! state :text-end math.huge)
      (c.assoc! state :index 0)))

  (fn live? [marker]
    (let [state (c.deref session)]
      (let [next (and marker (param state.web :AXNextTextMarkerForTextMarker
                                    marker))]
        (and next
             (param state.web :AXStringForTextMarkerRange
                    (hs.axuielement.axtextmarker.newRange marker next))
             true))))

  (fn text-marker [marker]
    "MARKER as one in the text: an element's, such as a heading's, gives its
    bounds, not its characters', as do those stepped to from it; a step away
    and back gives the text's."
    (let [state (c.deref session)]
      (let [web state.web
            previous (param web :AXPreviousTextMarkerForTextMarker marker)]
        (or (and previous (param web :AXNextTextMarkerForTextMarker previous))
            marker))))

  (fn relocate [point]
    "The marker before the character at POINT on screen, looked for in the
    element there."
    (let [state (c.deref session)]
      (let [web state.web
            app (hs.axuielement.applicationElementForPID (: web :pid))
            (ok element) (pcall #(: app :elementAtPosition point))
            range (and ok element
                       (param web :AXTextMarkerRangeForUIElement element))]
        (when range
          (var marker (text-marker (: range :startMarker)))
          (var found nil)
          (for [_ 1 tape-limit &until (or found (not marker))]
            (let [next (param web :AXNextTextMarkerForTextMarker marker)
                  bounds (and next (char-bounds web marker next))]
              (if (and bounds (> bounds.w 0) (inside? bounds point))
                  (set found marker)
                  (set marker (when (and next
                                         (state.before? next
                                                        (: range :endMarker)))
                                next)))))
          found))))

  (fn sync-tape []
    "Number Chromium's text afresh from the cursor, as markers can go stale
    when the page redraws what they are in, a code block coming into view,
    say. If the cursor's has, it is found again where it last showed; the
    other end of the selection is found on the new tape, or where it showed."
    (let [state (c.deref session)]
      (when (not (live? state.cursor))
        (c.assoc! state :cursor
                  (or (and state.cursor-point (relocate state.cursor-point))
                      state.cursor)))
      (reset-tape state.cursor)
      (when state.visual
        (when (not (live? state.anchor-marker))
          (c.assoc! state :anchor-marker
                    (and state.anchor-point (relocate state.anchor-point))))
        (c.assoc! state :anchor (or (and state.anchor-marker
                                         (tape-index state.anchor-marker))
                                    0)))))

  (fn caret-marker [i]
    (let [state (c.deref session)]
      (if state.tape?
          (tape-marker i)
          (param state.web :AXTextMarkerForIndex i))))

  (fn caret-index [marker]
    (let [state (c.deref session)]
      (if state.tape?
          (tape-index marker)
          (param state.web :AXIndexForTextMarker marker))))

  (fn index-range [web from to]
    "The text marker range from index FROM to TO (exclusive) of WEB."
    (let [a (caret-marker from)
          b (caret-marker to)]
      (when (and a b)
        (hs.axuielement.axtextmarker.newRange a b))))

  (fn caret-text [web i]
    "The text at index I of WEB: a character, mostly, but empty where a line
    wraps or a block ends, and led by the bullet at a list item's start."
    (let [state (c.deref session)]
      (if state.tape?
          (when (and (tape-marker i) (tape-marker (+ i 1)))
            (. state.texts i))
          (let [range (index-range web i (+ i 1))]
            (when range
              (param web :AXStringForTextMarkerRange range))))))

  (fn caret-char [web i]
    "The text of the character at index I of WEB and its bounds on screen."
    (let [state (c.deref session)]
      (let [range (index-range web i (+ i 1))]
        (when range
          (values (caret-text web i)
                  (if state.tape?
                      (char-bounds web (: range :startMarker)
                                   (: range :endMarker))
                      (param web :AXBoundsForTextMarkerRange range)))))))

  (fn caret-stop [web i]
    "The bounds of the character at I if the cursor can rest there: one that
    shows, not a line break, the empty boundary between blocks or an object,
    such as an image, which Chromium shows as U+FFFC."
    (let [(text bounds) (caret-char web i)]
      (when (and text (not= text "") (not (text:find "^[\r\n]"))
                 (not (text:find "￼")) bounds (> bounds.w 0) (> bounds.h 0))
        bounds)))

  (fn caret-step [web i delta]
    "The nearest index past I, in the direction of DELTA, the cursor can rest
    on."
    (let [state (c.deref session)]
      (let [limit state.text-end]
        (var found nil)
        (var j (+ i delta))
        (for [_ 1 caret-scan-limit
              &until (or found (< j state.text-start) (>= j limit))]
          (if (caret-stop web j)
              (set found j)
              (set j (+ j delta))))
        found)))

  (fn page-unit [web i unit]
    (let [marker (caret-marker i)
          range (and marker (param web
                                   (.. :AX unit :TextMarkerRangeForTextMarker)
                                   marker))
          from (and range (caret-index (: range :startMarker)))
          to (and range (caret-index (: range :endMarker)))]
      (when (and from to)
        (values from to))))

  (fn caret-line [web i]
    (page-unit web i :Line))

  (fn wrapped? [web i unit]
    "Whether the page splits a UNIT at I only where Chromium does, though
    the text goes on: where a line wraps or an inline element, such as a
    code span, starts or ends; and for a sentence, not after one's end."
    (let [a (caret-step web i -1)
          b (if (caret-stop web i) i (caret-step web i 1))
          a-bounds (and a (caret-stop web a))
          b-bounds (and b (caret-stop web b))]
      (when (and a-bounds b-bounds (< (- b a) 8))
        (let [gap (fcollect [j (+ a 1) (- b 1)] (caret-text web j))
              gap-text (table.concat gap)
              (_ line-to) (caret-line web a)]
          (and (= (length gap) (- b a 1)) (not (gap-text:find "[\r\n]"))
               (not (gap-text:find "￼"))
               (if (< (math.abs (- (. (center a-bounds) :y)
                                   (. (center b-bounds) :y)))
                      (/ (math.min a-bounds.h b-bounds.h) 2))
                   true
                   (and (not (accumulate [empty false _ text (ipairs gap)]
                               (or empty (= text ""))))
                        line-to (< a line-to) (<= line-to b)))
               (or (= unit :Paragraph)
                   (not (: (table.concat (fcollect [j (- b 8) (- b 1)]
                                           (or (caret-text web j) "")))
                           :find "[.!?]%W*$"))))))))

  (fn caret-unit [web i unit]
    "The start and end (exclusive) indices of the UNIT holding I, as the page
    splits the text: :Line (on screen), :Sentence or :Paragraph (a block).
    Chromium splits the last two where lines wrap and inline elements start
    or end too; they are joined."
    (let [state (c.deref session)]
      (var (from to) (page-unit web i unit))
      (when (and state.tape? from (not= unit :Line))
        ;; At a boundary, the unit given can be either side's.
        (let [later #(let [(_ to) (page-unit web $1 unit)]
                       (and to (> to $2) to))
              earlier #(let [from (page-unit web $1 unit)]
                         (and from (< from $2) from))]
          (var done false)
          (for [_ 1 max-lines &until (or done (not (wrapped? web to unit)))]
            (let [next-to (or (later to to) (later (+ to 1) to))]
              (if next-to (set to next-to) (set done true))))
          (set done false)
          (for [_ 1 max-lines &until (or done (not (wrapped? web from unit)))]
            (let [previous-from (or (earlier (- from 1) from)
                                    (earlier (- from 2) from))]
              (if previous-from (set from previous-from) (set done true))))))
      (when (and from to)
        (values from to))))

  (fn caret-first [web from to]
    (let [i (caret-step web (- from 1) 1)]
      (when (and i (< i to)) i)))

  (fn caret-last [web from to]
    (let [i (caret-step web to -1)]
      (when (and i (>= i from)) i)))

  (fn caret-at-x [web from to x]
    "The character of the line from FROM to TO (exclusive) under X, or the
    nearest one, found by bisecting the line's characters' left edges; only
    those the cursor can rest on, as the others' bounds can be anywhere."
    (let [first (caret-first web from to)
          last (caret-last web from to)
          left #(let [b (caret-stop web $)] (if b b.x math.huge))]
      (when (and first last)
        (var lo first)
        (var hi last)
        (while (< lo hi)
          (let [mid (math.ceil (/ (+ lo hi) 2))
                stop (caret-step web (- mid 1) 1)]
            (if (and stop (<= stop hi) (< (left stop) x))
                (set lo stop)
                (set hi (- mid 1)))))
        lo)))

  (fn caret-from [web i]
    "I if the cursor can rest there, or the nearest index after it that can."
    (if (caret-stop web i) i (caret-step web i 1)))

  (fn blank-codepoint? [c]
    (or (<= c 32) (= c 0xA0) (= c 0x1680) (<= 0x2000 c 0x200B) (= c 0x2028) (= c 0x2029)
        (= c 0x202F) (= c 0x205F) (= c 0x3000) (= c 0xFEFF) (= c 0xFFFC)))

  (fn punctuation-codepoint? [c]
    (or (< c 0xC0) (<= 0x2010 c 0x2BFF) (<= 0x3001 c 0x303F) (<= 0xFE30 c 0xFE4F)
        (<= 0xFF00 c 0xFF0F) (<= 0xFF1A c 0xFF20) (<= 0xFF3B c 0xFF40)
        (<= 0xFF5B c 0xFF65)))

  (fn char-class [text big?]
    "The class, as Vim's word motions see it, of the character TEXT ends with:
    :blank, or with BIG? :word, or else keyword characters, apart by script
    as in Vim, or :punct."
    (let [c (when (and text (not= text ""))
              (utf8.codepoint text (utf8.offset text -1)))]
      (if (or (not c) (blank-codepoint? c)) :blank
          big? :word
          (< c 0x80) (if (: (string.char c) :find "[%w_]") :word :punct)
          (punctuation-codepoint? c) :punct
          (<= 0x3040 c 0x309F) :hiragana
          (<= 0x30A0 c 0x30FF) :katakana
          (or (<= 0x3400 c 0x4DBF) (<= 0x4E00 c 0x9FFF) (<= 0xF900 c 0xFAFF)) :han
          (<= 0xAC00 c 0xD7AF) :hangul
          (<= 0x1F000 c 0x1FAFF) :emoji
          :word)))

  (fn word-motion [web i kind big?]
    "Where Vim's word motion KIND, :w, :b, :e or :ge, takes the cursor from I;
    with BIG?, W, B, E or gE, by words between blanks. Empty text, where a
    line wraps or a block ends, is blank."
    (let [state (c.deref session)]
      (let [memo {}
            class (fn [j]
                    (if (or (< j state.text-start) (>= j state.text-end))
                        :edge
                        (do
                          (when (= nil (. memo j))
                            (tset memo j (char-class (caret-text web j) big?)))
                          (. memo j))))
            delta (if (or (= kind :w) (= kind :e)) 1 -1)]
        (var j i)
        (var steps 0)

        (fn skip [c]
          (while (and (= (class j) c) (< steps caret-scan-limit))
            (set j (+ j delta))
            (set steps (+ steps 1))))

        (fn extend [c]
          "Move to the far end, in the direction of the motion, of the run of C."
          (while (and (= (class (+ j delta)) c) (< steps caret-scan-limit))
            (set j (+ j delta))
            (set steps (+ steps 1))))

        (case kind
          :w (let [c (class j)]
               (when (not= c :blank) (skip c))
               (skip :blank))
          :ge (let [c (class j)]
                (when (not= c :blank) (skip c))
                (skip :blank))
          _ (do
              (set j (+ j delta))
              (skip :blank)
              (extend (class j))))
        (when (and (not= (class j) :edge) (not= (class j) :blank)
                   (< steps caret-scan-limit))
          (if (caret-stop web j) j (caret-step web j delta))))))

  (fn unit-motion [web i unit forward?]
    "Vim's ) and ( for UNIT :Sentence, to the next sentence's start or this
    one's, or the one before if at it; } and { for :Paragraph, to this block's
    end or start, or the next one's or the one before's if at it."
    (let [(from to) (caret-unit web i unit)]
      (when from
        (if (and forward? (= unit :Sentence))
            (let [target (caret-from web to)]
              ;; At a sentence's start, WebKit gives the one before it.
              (if (and target (> target i)) target
                  (let [next (caret-step web i 1)
                        (_ next-to) (when next (caret-unit web next unit))]
                    (when next-to (caret-from web next-to)))))
            forward?
            (let [last (caret-step web to -1)]
              (if (and last (> last i)) last
                  (let [next (caret-step web i 1)
                        (_ next-to) (when next (caret-unit web next unit))]
                    (when next-to (caret-step web next-to -1)))))
            (let [first (caret-from web from)]
              (if (and first (< first i)) first
                  (let [prev (caret-step web i -1)
                        (prev-from) (when prev (caret-unit web prev unit))]
                    (when prev-from (caret-from web prev-from)))))))))

  (fn heading-markers [web]
    "The text markers where the page's headings start, in order; but not
    those hidden for screen readers only, a pixel or two wide, such as
    ChatGPT's \"You said:\". (Those off screen can be a pixel high.)"
    (icollect [_ heading (ipairs (or (param web :AXUIElementsForSearchPredicate
                                            {:AXSearchKey :AXHeadingSearchKey
                                             :AXDirection :AXDirectionNext
                                             :AXResultsLimit -1
                                             :AXVisibleOnly false})
                                     []))]
      (let [size (attr heading :AXSize)
            range (when (or (not size) (> size.w 2))
                    (param web :AXTextMarkerRangeForUIElement heading))]
        (when range
          (: range :startMarker)))))

  (fn tape-section-motion [web forward? land]
    "Section motions on Chromium, where headings can be far: one is found by
    comparing its marker with the cursor's, and the tape numbered afresh
    from it to LAND, as section-motion does, on the text around it."
    (let [state (c.deref session)]
      (let [cursor state.cursor
            before? state.before?
            markers (heading-markers web)
            order (if forward? markers
                      (fcollect [k (length markers) 1 -1] (. markers k)))
            marker-at #(and $ (caret-marker $))
            landed (fn [start]
                     (reset-tape (text-marker start))
                     (marker-at (land 0)))
            found (accumulate [found nil _ start (ipairs order) &until found]
                    (when (if forward? (not (before? start cursor))
                              (before? start cursor))
                      (let [m (landed start)]
                        (when (and m
                                   (if forward?
                                       (not (before? m cursor))
                                       (not (before? cursor m))))
                          m))))
            ;; Text shown to screen readers only is a pixel or two in size.
            hidden? #(let [leaf (param web :AXUIElementForTextMarker
                                       (caret-marker $))
                           size (and leaf (attr leaf :AXSize))]
                       (and size (<= size.w 2)))
            ;; A chat's composer comes after the conversation: its end is
            ;; before the next text field's start.
            field (when forward?
                    (. (or (param web :AXUIElementsForSearchPredicate
                                  {:AXSearchKey :AXTextFieldSearchKey
                                   :AXStartElement (param web
                                                          :AXUIElementForTextMarker
                                                          cursor)
                                   :AXDirection :AXDirectionNext
                                   :AXResultsLimit 1
                                   :AXVisibleOnly false})
                           []) 1))
            field-range (and field
                             (param web :AXTextMarkerRangeForUIElement field))
            target (or found
                       (if field-range
                           (do
                             (reset-tape (text-marker (: field-range
                                                         :startMarker)))
                             (var j (caret-step web 0 -1))
                             (for [_ 1 caret-scan-limit
                                   &until (not (and j (hidden? j)))]
                               (set j (caret-step web j -1)))
                             (marker-at j))
                           ;; Otherwise the page's end or start, as far as the
                           ;; tape goes.
                           (let [delta (if forward? 1 -1)]
                             (reset-tape cursor)
                             (for [_ 1 tape-limit
                                   &until (not (tape-extend delta))]
                               nil)
                             (marker-at (if forward?
                                            (caret-step web state.hi -1)
                                            (caret-from web state.lo))))))]
        (c.assoc! state :cursor (or target cursor))
        (sync-tape)
        (when target 0))))

  (fn section-motion [web i keys]
    "Vim's ]] and [[, to the next or previous heading, and ][ and [], to the
    end of this section or the one before, a section running from a heading
    to the next; the page's end or start when there is none."
    (let [state (c.deref session)]
      (let [forward? (= (keys:sub 1 1) "]")
            heading? (= (keys:sub 1 1) (keys:sub 2 2))
            land #(if heading? (caret-from web $) (caret-step web $ -1))]
        (if state.tape?
            (tape-section-motion web forward? land)
            (let [starts (icollect [_ marker (ipairs (heading-markers web))]
                           (caret-index marker))
                  _ (table.sort starts)
                  order (if forward? starts
                            (fcollect [k (length starts) 1 -1] (. starts k)))
                  found (accumulate [found nil _ start (ipairs order)
                                     &until found]
                          (let [j (land start)]
                            (when (and j (if forward? (> j i) (< j i)))
                              j)))]
              (or found (if forward?
                            (caret-step web state.text-end -1)
                            (caret-from web 0))))))))

  (fn caret-bounds []
    (let [state (c.deref session)]
      (caret-stop state.web state.index)))

  (fn selection-pieces [from to]
    "The text from index FROM to TO (exclusive) a line at a time, as the
    first and last characters the cursor can rest on of each, for drawing
    the selection where the page can't show it."
    (let [state (c.deref session)]
      (let [web state.web
            pieces []]
        (var i (caret-from web from))
        (for [_ 1 max-lines &until (or (not i) (>= i to))]
          (let [(_ line-to) (caret-line web i)
                stop (math.min (if (and line-to (> line-to i)) line-to (+ i 1))
                               to)
                last (caret-last web i stop)]
            (when last
              (table.insert pieces [i last]))
            (set i (caret-from web stop))))
        pieces)))

  (fn selection-rectangles [frame]
    "The selection's lines drawn in FRAME, Chromium's being drawn rather than
    shown by the page. Characters' bounds are asked for one at a time: a
    range's across elements are the whole page's."
    (let [state (c.deref session)]
      (icollect [_ [first last] (ipairs (or state.pieces []))]
        (let [a (caret-stop state.web first)
              b (caret-stop state.web last)]
          (when (and a b (inside? frame (center a)))
            (let [top (math.min a.y b.y)]
              {:type :rectangle
               :action :fill
               :frame {:x (- a.x frame.x)
                       :y (- top frame.y)
                       :w (- (+ b.x b.w) a.x)
                       :h (- (math.max (+ a.y a.h) (+ b.y b.h)) top)}
               :fillColor {:hex palette.caret :alpha 0.4}}))))))

  (fn floating-composer [web view]
    "The top of a chat's composer, a text field floating over the bottom of
    the page's VIEW, or false: Chromium's chat apps (ChatGPT, say) keep it
    there, and text under it doesn't show."
    (var box nil)
    (var e nil)
    ;; The lowest text field on screen.
    (each [_ field (ipairs (or (param web :AXUIElementsForSearchPredicate
                                      {:AXSearchKey :AXTextFieldSearchKey
                                       :AXDirection :AXDirectionNext
                                       :AXResultsLimit 10
                                       :AXVisibleOnly true})
                               []))]
      (let [frame (attr field :AXFrame)]
        (when (and frame (or (not box) (> frame.y box.y)))
          (set box frame)
          (set e (attr field :AXParent)))))
    ;; The outermost box around it that is still the composer's.
    (for [_ 1 20 &until (or (not e) (= e web))]
      (let [frame (attr e :AXFrame)]
        (if (and frame (< frame.h (/ view.h 3)))
            (do
              (set box frame)
              (set e (attr e :AXParent)))
            (set e nil))))
    (or (and box (< (- (+ view.y view.h) (+ box.y box.h)) (/ view.h 10))
             (> box.y (+ view.y (/ view.h 2))) box.y) false))

  (fn caret-viewport []
    "The part of the page on screen: the scroll area the web area is in, less
    a chat's composer on Chromium."
    (let [state (c.deref session)]
      (let [parent (attr state.web :AXParent)
            frame (if (and parent (= (attr parent :AXRole) :AXScrollArea))
                      (attr parent :AXFrame)
                      (attr state.web :AXFrame))
            view (and frame (intersection frame (screen-clip)))]
        (when (and view state.tape? (= nil state.composer-top))
          (c.assoc! state :composer-top (floating-composer state.web view)))
        (if (and view state.tape? state.composer-top
                 (< view.y state.composer-top (+ view.y view.h)))
            {:x view.x :y view.y :w view.w :h (- state.composer-top view.y)}
            view))))

  (fn caret-title []
    (let [state (c.deref session)]
      (.. (case state.visual
            :char "Caret: visual"
            :line "Caret: visual line"
            _ :Caret) (if state.pending (.. "  " state.pending) ""))))

  (fn render-caret []
    (let [state (c.deref session)]
      (let [bounds (caret-bounds)
            anchor (and state.visual state.tape?
                        (caret-stop state.web state.anchor))]
        ;; Where to find them again should Chromium redraw their text.
        (when bounds
          (c.assoc! state :cursor-point (center bounds)))
        (when anchor
          (c.assoc! state :anchor-point (center anchor)))
        (each [_ {: canvas : frame : screen} (ipairs state.canvases)]
          (let [elements (selection-rectangles frame)]
            (when (and (c.deref hud-shown?) (= (: screen :id) state.hud-screen))
              (each [_ element (ipairs (hud-elements frame
                                                     (which-key.bottom-frame screen)
                                                     (caret-title) palette.caret
                                                     (caret-bindings state.visual)))]
                (table.insert elements element)))
            (when (and bounds (inside? frame (center bounds)))
              (table.insert elements
                            {:type :rectangle
                             :action :strokeAndFill
                             :frame {:x (- bounds.x frame.x)
                                     :y (- bounds.y frame.y)
                                     :w bounds.w
                                     :h bounds.h}
                             ;; Outlined in dark to show on light pages too.
                             :fillColor {:hex palette.cursor :alpha 0.75}
                             :strokeColor {:hex palette.border}
                             :strokeWidth 1.5}))
            (: canvas :replaceElements elements))))))

  (fn reveal-caret []
    "Scroll the page so that a few lines around the cursor show."
    (let [bounds (caret-bounds)
          view (caret-viewport)]
      (when (and bounds view)
        (let [margin (* 3 bounds.h)
              above (- (+ view.y margin) bounds.y)
              below (- (+ bounds.y bounds.h margin) (+ view.y view.h))
              dy (if (> above 0) above
                     (> below 0) (- below)
                     0)]
          (when (not= dy 0)
            (scroll-at (center view) 0 dy))))))

  (fn caret-selection []
    "The start and end (exclusive) of the text selected from the anchor to the
    cursor, both included, or the whole lines they are on."
    (let [state (c.deref session)]
      (let [web state.web
            lo (math.min state.anchor state.index)
            hi (math.max state.anchor state.index)]
        (if (= state.visual :line)
            (let [(from) (caret-line web lo)
                  (_ to) (caret-line web hi)]
              (values (or from lo) (or to (+ hi 1))))
            (values lo (+ hi 1))))))

  (fn select-caret-range []
    "Select the page's text from the anchor to the cursor; on Chromium, which
    ignores this, note the lines to draw instead."
    (let [state (c.deref session)]
      (let [(from to) (caret-selection)]
        (if state.tape?
            (c.assoc! state :pieces (selection-pieces from to))
            (let [range (index-range state.web from to)]
              (when range
                (pcall #(: state.web :setAttributeValue
                           :AXSelectedTextMarkerRange range))))))))

  (fn move-caret [i ?goal-x ?stay]
    "Put the cursor on I; ?GOAL-X is the column vertical moves keep to. The
    page scrolls to show it unless ?STAY."
    (let [state (c.deref session)]
      (when i
        (c.assoc! state :index i)
        (c.assoc! state :goal-x ?goal-x)
        (when state.tape?
          (c.assoc! state :cursor (caret-marker i)))
        (when state.visual
          (select-caret-range))
        (when (not ?stay)
          (reveal-caret))
        (render-caret))))

  (fn set-visual [kind]
    "Select by KIND, :char or :line, from the cursor on, or switch to it while
    selecting; KIND again, or nil, stops selecting."
    (let [state (c.deref session)]
      (if (or (not kind) (= kind state.visual))
          (do
            (c.assoc! state :visual nil)
            (c.assoc! state :pieces nil)
            (deselect-web state.web))
          (do
            (when (not state.visual)
              (c.assoc! state :anchor state.index)
              (c.assoc! state :anchor-marker state.cursor)
              ;; Focused, the page shows the selection as active.
              (pcall #(: state.web :setAttributeValue :AXFocused true)))
            (c.assoc! state :visual kind)
            (select-caret-range)))
      (render-caret)))

  (fn yank-selection []
    "Copy the selected text and stop selecting, the cursor at its start, as
    Vim does."
    (let [state (c.deref session)]
      (let [(from to) (caret-selection)
            range (index-range state.web from to)
            start (math.min state.anchor state.index)]
        (copy-text (let [text (and range
                                   (if state.tape?
                                       (chromium-string state.web
                                                        (: range :startMarker)
                                                        (: range :endMarker))
                                       (param state.web
                                              :AXStringForTextMarkerRange range)))]
                     ;; Lines end with one line break, however far apart blocks are.
                     (if (and text (= state.visual :line))
                         (pick-values 1 (text:gsub "\n+$" "\n"))
                         text)))
        (c.assoc! state :index start)
        (when state.tape?
          (c.assoc! state :cursor (caret-marker start)))
        (c.assoc! state :goal-x nil)
        (set-visual nil)
        (reveal-caret))))

  (fn swap-caret-ends []
    (let [state (c.deref session)]
      (let [anchor state.anchor]
        (c.assoc! state :anchor state.index)
        (c.assoc! state :anchor-marker state.cursor)
        (move-caret anchor))))

  (fn resync []
    (let [state (c.deref session)]
      (sync-tape)
      (when state.visual
        (select-caret-range))))

  (fn follow-caret []
    "Redraw the cursor, as the page can scroll by other means; on Chromium,
    first find it again if the page redrew its text."
    (let [state (c.deref session)]
      (when (and state.tape? (not state.lost) (not (caret-bounds)))
        (resync)
        (c.assoc! state :lost (not (caret-bounds))))
      (render-caret)))

  (fn line-from [i direction goal]
    "The character in column GOAL of the line after I's, for DIRECTION 1, or
    before it, for -1."
    (let [state (c.deref session)]
      (let [web state.web
            (from to) (caret-line web i)
            next (when from
                   (if (> direction 0)
                       (caret-step web (- to 1) 1)
                       (caret-step web from -1)))
            (next-from next-to) (when next (caret-line web next))]
        (when next-from
          (or (caret-at-x web next-from next-to goal) next)))))

  (fn caret-goal []
    (let [state (c.deref session)]
      (let [bounds (caret-bounds)]
        (or state.goal-x (and bounds (+ bounds.x (/ bounds.w 2)))))))

  (fn caret-vertical [direction]
    "Move the cursor a line down (DIRECTION 1) or up (-1), keeping to its
    column."
    (let [state (c.deref session)]
      (let [goal (caret-goal)]
        (when goal
          (move-caret (line-from state.index direction goal) goal)))))

  (fn scroll-caret [direction amount]
    "Scroll the page down (DIRECTION 1) or up (-1) by AMOUNT: :line, as
    Vim's C-e and C-y, or :page, as C-f and C-b (two lines less), the cursor
    moving only to stay a few lines from the edge, or :half, as C-d and C-u,
    the cursor going as far, so that it stays where it shows. The cursor
    moves first, the page as it shows now."
    (let [state (c.deref session)]
      (let [bounds (caret-bounds)
            view (caret-viewport)
            goal (caret-goal)]
        (when (and bounds view goal)
          (let [half? (= amount :half)
                dy (case amount
                     :half (math.floor (/ view.h 2))
                     :page (math.max bounds.h (- view.h (* 2 bounds.h)))
                     _ bounds.h)
                margin (* 3 bounds.h)
                far-enough? (if half?
                                #(>= (* direction (- $.y bounds.y))
                                     (- dy (/ $.h 2)))
                                (> direction 0)
                                #(>= (- $.y dy) (+ view.y margin))
                                #(<= (+ $.y $.h dy margin) (+ view.y view.h)))]
            (var i state.index)
            (var at bounds)
            (for [_ 1 max-lines &until (or (not at) (far-enough? at))]
              (let [next (line-from i direction goal)
                    next-bounds (and next (caret-stop state.web next))]
                (if next-bounds
                    (do
                      (set i next)
                      (set at next-bounds))
                    (set at nil))))
            (when (not= i state.index)
              (move-caret i goal true))
            ;; Where to find the ends again, should Chromium redraw their text
            ;; before they next show: as far up or down as the page goes.
            (each [_ point (pairs {:cursor state.cursor-point
                                   :anchor state.anchor-point})]
              (set point.y (- point.y (* direction dy))))
            (scroll-at (center view) 0 (* -1 direction dy))
            ;; Should the page not scroll as far, at its end, say.
            (let [web state.web]
              (c.assoc! state :revealer
                        (hs.timer.doAfter caret-follow-interval
                                          #(when (= (?. (c.deref session) :web)
                                                    web)
                                             (reveal-caret)
                                             (render-caret))))))))))

  (fn caret-line-end [end?]
    (let [state (c.deref session)]
      (let [(from to) (caret-line state.web state.index)]
        (when from
          (if end?
              (move-caret (caret-last state.web from to) math.huge)
              (move-caret (caret-first state.web from to)))))))

  (local shifted-keys {:9 "(" :0 ")" "[" "{" "]" "}" :4 "$" :/ "?"})

  (fn typed-key [event]
    "What a key event types on a US layout, as Vim names keys, or nil when
    Cmd, Ctrl or Alt is held."
    (let [key (. hs.keycodes.map (: event :getKeyCode))
          flags (: event :getFlags)]
      (when (and key (not (or flags.cmd flags.ctrl flags.alt)))
        (if (not flags.shift) key
            (. shifted-keys key) (. shifted-keys key)
            (= (length key) 1) (key:upper)))))

  (local caret-motions
         {:h #(caret-step $1 $2 -1)
          :l #(caret-step $1 $2 1)
          :w #(word-motion $1 $2 :w)
          :b #(word-motion $1 $2 :b)
          :e #(word-motion $1 $2 :e)
          :ge #(word-motion $1 $2 :ge)
          :W #(word-motion $1 $2 :w true)
          :B #(word-motion $1 $2 :b true)
          :E #(word-motion $1 $2 :e true)
          :gE #(word-motion $1 $2 :ge true)
          ")" #(unit-motion $1 $2 :Sentence true)
          "(" #(unit-motion $1 $2 :Sentence false)
          "}" #(unit-motion $1 $2 :Paragraph true)
          "{" #(unit-motion $1 $2 :Paragraph false)
          "]]" #(section-motion $1 $2 "]]")
          "[[" #(section-motion $1 $2 "[[")
          "][" #(section-motion $1 $2 "][")
          "[]" #(section-motion $1 $2 "[]")})
  (local caret-prefixes {:g true "[" true "]" true})

  (fn on-caret-key [event]
    "Vim's motions move the cursor: h/l a character, j/k a line, 0/$ to the
    line's ends, w/b/e/ge and W/B/E/gE by words, )/( by sentences, }/{ by
    paragraphs and ]]/[[/][/[] by sections, from heading to heading; C-e/C-y
    scroll a line, C-f/C-b a page and C-d/C-u half a page, the cursor
    along. v selects from the cursor by characters and V by lines, y copies the
    selection, o goes to its other end and ESC stops selecting. ESC when not
    selecting, C-g or q leaves. Other keys, Cmd-c say, leave caret mode,
    keeping the selection, and go through; but on Chromium, where the
    selection is only drawn, Cmd-c copies it as y does."
    (let [state (c.deref session)]
      (let [key (. hs.keycodes.map (: event :getKeyCode))
            flags (: event :getFlags)
            typed (typed-key event)
            pending state.pending
            keys (if pending (.. pending (or typed "")) typed)
            motion (and keys (. caret-motions keys))]
        (c.assoc! state :pending nil)
        (when state.tape?
          (resync)
          (c.assoc! state :lost false))
        (if (and flags.ctrl (= key :g))
            (do
              (hide-hints) true)
            motion
            (do
              (move-caret (motion state.web state.index)) true)
            ;; Any other key after a prefix only cancels it, as in Vim.
            pending
            (do
              (render-caret) true)
            (and typed (. caret-prefixes typed))
            (do
              (c.assoc! state :pending typed)
              (render-caret)
              true)
            (= key :escape)
            (do
              (if state.visual (set-visual nil) (hide-hints))
              true)
            (= typed :q)
            (do
              (hide-hints) true)
            (= typed :v)
            (do
              (set-visual :char) true)
            (= typed :V)
            (do
              (set-visual :line) true)
            (and (= typed :y) state.visual)
            (do
              (yank-selection) true)
            (and (= typed :o) state.visual)
            (do
              (swap-caret-ends) true)
            (and flags.ctrl (= key :e))
            (do
              (scroll-caret 1 :line) true)
            (and flags.ctrl (= key :y))
            (do
              (scroll-caret -1 :line) true)
            (and flags.ctrl (= key :d))
            (do
              (scroll-caret 1 :half) true)
            (and flags.ctrl (= key :u))
            (do
              (scroll-caret -1 :half) true)
            (and flags.ctrl (= key :f))
            (do
              (scroll-caret 1 :page) true)
            (and flags.ctrl (= key :b))
            (do
              (scroll-caret -1 :page) true)
            (= typed :j)
            (do
              (caret-vertical 1) true)
            (= typed :k)
            (do
              (caret-vertical -1) true)
            (= typed :0)
            (do
              (caret-line-end false) true)
            (= typed "$")
            (do
              (caret-line-end true) true)
            (= typed "?")
            (do
              (toggle-hud)
              (render-caret) true)
            ;; Chromium's selection is only drawn, so Cmd-c can't copy it.
            (and flags.cmd (= key :c) state.visual state.tape?)
            (do
              (yank-selection)
              (hide-hints) true)
            (do
              (hide-hints) false)))))

  (fn [hint]
    "Put a cursor at the start of HINT, a web text line, to move it with
    the keyboard."
    (hide-hints)
    (let [web hint.web?
          tape? (and web (chromium-web? web))
          start (and web hint.start
                     (if tape? 0 (param web :AXIndexForTextMarker hint.start)))
          text-end (and web
                        (if tape? math.huge
                            (param web :AXIndexForTextMarker
                                   (attr web :AXEndTextMarker))))]
      (if (not (and start text-end))
          (minibuffer.message "The caret only works on web pages for now")
          (do
            (c.reset! session
                      {: web
                       :index start
                       :text-start (if tape? (- math.huge) 0)
                       : text-end
                       : tape?
                       :cursor hint.start
                       :before? (marker-order web)
                       :hud-screen (: (hs.screen.mainScreen) :id)
                       :canvases (make-canvases)
                       :tap (hs.eventtap.new [types.keyDown] on-caret-key)})
            (let [state (c.deref session)]
              (when tape?
                (reset-tape hint.start))
              (when (not (caret-stop web start))
                (c.assoc! state :index (or (caret-step web start 1) start))
                (when tape?
                  (c.assoc! state :cursor (caret-marker state.index))))
              ;; The cursor follows the page as it scrolls by other means.
              (c.assoc! state :follower
                        (hs.timer.doEvery caret-follow-interval follow-caret))
              (render-caret)
              (: state.tap :start)))))))

(set caret-mode (define-caret-mode))

(fn link? [_ role]
  (= role :AXLink))

(fn show-link-hints []
  "Label only the links, like ace-link."
  (show-hints link? "No links found"))

(fn show-voice-hints []
  "Label what can be clicked with numbers, and listen for one to be said."
  (c.reset! voice-next? true)
  (show-hints))

(fn menu-search []
  "Choose one of the frontmost app's menu items by name and pick it, like
  M-x for menus."
  (let [app (hs.application.frontmostApplication)
        all (if app (menu-candidates app) [])
        apple? #(= ($.text:sub 1 (length "Apple ›")) "Apple ›")
        ;; The app's own menus first, the Apple menu last.
        items (icollect [_ c (ipairs all)]
                (when (not (apple? c)) c))]
    (each [_ c (ipairs all)] (when (apple? c) (table.insert items c)))
    (if (= (length items) 0)
        (minibuffer.message "No menu items")
        (minibuffer.completing-read (.. (app:name) " menu: ") items
                                    {:on-accept (fn [c]
                                                  (when c (press c.element)))}))))

{: show-hints
 : show-link-hints
 : show-voice-hints
 : menu-search
 : hide-hints
 : scroll-mode
 : search
 : make-labels
 :current (fn [] (c.deref session))
 :collect collect-candidates}
