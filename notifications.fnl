;; Notification Center from the keyboard, through its accessibility tree.
;; A banner that peeks in (top right) can be buried (swiped away into
;; Notification Center) or cleared (removed for good).  Burying drags the
;; banner off to the right with synthetic mouse events, as a trackpad swipe
;; can't be synthesised; the pointer is put back right after.

(require-macros :lib.clojure)
(local {: some
        : find-first
        : first
        : keep
        : sort-by
        : conj!
        : atom
        : deref
        : reset!
        : swap!
        : inc} (require :lib.core))

(local minibuffer (require :lib.minibuffer))
(local menu-extras (require :lib.menu-extras))

(fn ax [element attribute]
  (: element :attributeValue attribute))

(fn find [element pred ?depth]
  "Depth-first search below ELEMENT for the first element satisfying PRED."
  (let [depth (or ?depth 0)]
    (if (pred element) element (< depth 14)
        (some (fn [child] (find child pred (+ depth 1)))
              (or (ax element :AXChildren) [])))))

(fn find-all [element pred]
  (let [found []]
    (find element #(do
                     (when (pred $1) (conj! found $1))
                     false))
    found))

(fn window []
  "Notification Center's (screen-wide, transparent) window, if it is running."
  (when-let [app (hs.application.get :com.apple.notificationcenterui)]
            (?. (ax (hs.axuielement.applicationElement app) :AXWindows) 1)))

(fn open? []
  (let [w (window)]
    (and w (find w #(= (ax $1 :AXIdentifier) :widget-editor-button)) true)))

(fn clock []
  "The menu bar clock, which toggles Notification Center."
  (menu-extras.find :com.apple.menuextra.clock))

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
                                    (if value (on-found value)
                                        on-timeout (on-timeout)))))))))

(fn toggle []
  "Show or hide Notification Center (as clicking the menu bar clock)."
  (if-let [c (clock)] (: c :performAction :AXPress)
          (minibuffer.message "Can't find the clock in the menu bar")))

(fn open []
  "Show Notification Center, or hide it when it is shown."
  (toggle))

(fn press-menu-item [title on-done]
  (wait-for #(let [w (window)]
               (and w
                    (find w
                          #(and (= (ax $1 :AXRole) :AXMenuItem)
                                (or (= (ax $1 :AXTitle) title)
                                    (= (ax $1 :AXDescription) title))))))
            (fn [item]
              (: item :performAction :AXPress)
              (on-done))
            #(minibuffer.message (.. "Can't find \"" title "\""))))

(fn clear-all-now []
  (let [was-open? (open?)
        close #(when (and (not was-open?) (open?)) (toggle))]
    (when (not was-open?) (toggle))
    (wait-for #(let [w (and (open?) (window))]
                 (and w (find w #(= (ax $1 :AXIdentifier) :xmark))))
              (fn [button]
                (: button :performAction :AXShowMenu)
                (press-menu-item "Clear All Notifications"
                                 #(hs.timer.doAfter 0.5 close)))
              #(do
                 (minibuffer.message "Nothing to clear")
                 (close)))))

(fn clear-all []
  "Clear every notification in Notification Center, after confirmation."
  (minibuffer.y-or-n-p "Clear all notifications?" clear-all-now))

(fn on-screen? [element]
  "Whether ELEMENT's top left corner is on a screen (not sliding in from
  beyond the edge)."
  (let [frame (ax element :AXFrame)]
    (and frame (some #(: (hs.geometry.point frame.x frame.y) :inside
                         (: $1 :fullFrame))
                     (hs.screen.allScreens)))))

(fn current []
  "The notification peeking in at the top right: the topmost banner, or the
  topmost alert (alerts stay until dismissed) when no banner is showing.
  Several notifications from one app are grouped into a stack, which counts
  as one notification."
  (let [w (and (not (open?)) (window))
        ;; Frames read once: a notification can vanish between reads.
        top-of (fn [elements]
                 (?. (first (sort-by #(. $1 2)
                                     (keep #(when-let [f (ax $1 :AXFrame)]
                                                      [$1 f.y])
                                           elements))) 1))
        of-kind (fn [subrole]
                  (find-all w
                            #(and (let [s (ax $1 :AXSubrole)]
                                    (or (= s subrole) (= s (.. subrole :Stack))))
                                  (on-screen? $1))))]
    (when w
      (or (top-of (of-kind :AXNotificationCenterBanner))
          (top-of (of-kind :AXNotificationCenterAlert))))))

(fn with-current [f]
  (if (open?)
      (minibuffer.message "Notification Center is open")
      (if-let [n (current)] (f n)
              (minibuffer.message "No notification on screen"))))

(fn clear-current []
  "Remove the notification peeking in at the top right for good (a whole
  stack, which has Clear All instead of Close)."
  (with-current (fn [n]
                  (let [named #(= (string.match $1 "^Name:([^\n]*)") $2)
                        actions (or (: n :actionNames) [])
                        close (or (find-first #(or (= $1 :AXClose)
                                                   (named $1 :Close))
                                              actions)
                                  (find-first #(named $1 "Clear All") actions))]
                    (if close
                        (: n :performAction close)
                        (minibuffer.message "This notification can't be closed"))))))

(fn drag-away [n]
  "Drag notification N off to the right, then put the pointer back."
  (let [frame (ax n :AXFrame)
        ;; Left of centre, clear of the close button and any action buttons.
        start {:x (+ frame.x (* frame.w 0.3)) :y (+ frame.y (/ frame.h 2))}
        saved (hs.mouse.absolutePosition)
        types hs.eventtap.event.types
        post #(: (hs.eventtap.event.newMouseEvent $1 $2) :post)
        steps 18
        distance 300]
    (post types.leftMouseDown start)
    (let [step (atom 0)
          timer (atom nil)]
      (reset! timer
              (hs.timer.doEvery 0.012
                                (fn []
                                  (swap! step inc)
                                  (let [at {:x (+ start.x
                                                  (* distance
                                                     (/ (deref step) steps)))
                                            :y start.y}]
                                    (if (< (deref step) steps)
                                        (post types.leftMouseDragged at)
                                        (do
                                          (: (deref timer) :stop)
                                          (post types.leftMouseUp at)
                                          (hs.timer.doAfter 0.05
                                                            #(hs.mouse.absolutePosition saved)))))))))))

(fn settled [n on-settled]
  "Call ON-SETTLED once N has finished sliding in."
  (let [last (atom nil)]
    (wait-for #(let [x (?. (ax n :AXFrame) :x)
                     still? (and x (= x (deref last)))]
                 (reset! last x)
                 still?) #(on-settled) #(on-settled))))

(fn bury-current []
  "Swipe the notification peeking in at the top right away into
  Notification Center, keeping it there."
  (with-current (fn [n]
                  (settled n #(drag-away n)))))

{: open : clear-all : clear-current : bury-current}
