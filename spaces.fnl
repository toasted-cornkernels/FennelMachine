"Spaces as tabs, like tab-bar-mode: switch by position, step left and right,
return to the last Space, pick one from a list, add and close desktops"

(require-macros :lib.clojure)
(ns spaces
  (:require [lib.core :refer [filter remove keep find-first index-of distinct
                              sort-by map-indexed mapcat index-by concat take
                              range first last count inc assoc! atom deref
                              swap! reset!]]
            [lib.string :as str]
            [lib.minibuffer :as minibuffer]
            [system-shortcuts :as system-shortcuts]))

;; Symbolic hotkeys of Keyboard Shortcuts › Mission Control.
(def move-left-hotkey 79)
(def move-right-hotkey 81)
(def desktop-1-hotkey 118)
(def max-desktop-hotkeys 16)

;; Space IDs, most recently shown first. Kept in hs.settings so that a reload
;; doesn't forget them; IDs last until the Dock restarts, and gone ones are
;; skipped.
(def recent-key :spaces.recent)
(def recent-limit 50)
(def recent (atom []))
(def watcher (atom nil))
;; Kept here so that pending timers aren't garbage collected.
(def timer (atom nil))

(defn screen-spaces [screen]
  (or (hs.spaces.spacesForScreen (or screen (hs.screen.mainScreen))) []))

(defn desktops
  "The user desktops of SCREEN, numbered as Mission Control numbers them."
  [screen]
  (filter #(= (hs.spaces.spaceType $1) :user) (screen-spaces screen)))

(defn position
  "The index, from 1, of X in XS, or nil."
  [xs x]
  (some-> (index-of #(= x $1) xs) (inc)))

(defn screen-of [space]
  (find-first #(position (screen-spaces $1) space) (hs.screen.allScreens)))

(defn own-window
  "The most recently used window shown only on SPACE, e.g. a full-screen app's."
  [space]
  (find-first #(let [spaces (or (hs.spaces.windowSpaces $1) [])]
                 (and (= (length spaces) 1) (= (. spaces 1) space)))
              ((. (require :buffers) :windows))))

(defn stop-timer! []
  (when-let [t (deref timer)]
    (t:stop)))

(defn goto-space
  "Show SPACE with the usual slide: a desktop through its Switch to Desktop
  shortcut, a full-screen Space by focusing its window. Otherwise, or if that
  didn't get there, through Mission Control."
  [space]
  (let [n (position (desktops (screen-of space)) space)
        win (when (not n) (own-window space))]
    (cond (and n (<= n max-desktop-hotkeys))
          (system-shortcuts.run (+ desktop-1-hotkey n -1))

          win
          (do
            (win:focus)
            (stop-timer!)
            (reset! timer (hs.timer.doAfter
                           1 #(when (not= (hs.spaces.focusedSpace) space)
                                (hs.spaces.gotoSpace space)))))

          :else
          (hs.spaces.gotoSpace space))))

(defn goto-space-number
  "Show the Nth Space of the screen in Mission Control's order, counting
  full-screen apps, like tab-bar-select-tab."
  [n]
  (if-let [space (. (screen-spaces) n)]
    (goto-space space)
    (minibuffer.message (.. "No Space " n))))

(defn space-left [] (system-shortcuts.run move-left-hotkey))
(defn space-right [] (system-shortcuts.run move-right-hotkey))

(defn visit [space]
  (when space
    (swap! recent (fn [spaces]
                    (take recent-limit
                          (concat [space] (remove #(= $1 space) spaces)))))
    (hs.settings.set recent-key (deref recent))))

(defn history-count [] (count (deref recent)))

(defn clear-history
  "Forget the order Spaces were shown in, but for the current one."
  []
  (reset! recent [])
  (hs.settings.clear recent-key)
  (visit (hs.spaces.focusedSpace)))

(defn last-space
  "Go back to the previously shown Space, like tab-recent."
  []
  (let [focused (hs.spaces.focusedSpace)
        previous (find-first #(and (not= $1 focused) (screen-of $1))
                             (deref recent))]
    (if previous
        (goto-space previous)
        (minibuffer.message "No previous Space"))))

(defn windows-by-id
  "Every titled window, on any Space; hs.window.get only sees the current one."
  []
  (index-by (fn [w] (w:id))
            (: ((. (require :buffers) :init)) :getWindows)))

(defn space-windows [space by-id]
  (keep #(. by-id $1) (or (hs.spaces.windowsForSpace space) [])))

(defn space-name [space by-id]
  (let [n (position (desktops (screen-of space)) space)
        app (some-> (space-windows space by-id) (. 1) (: :application))]
    (if n (.. "Desktop " n)
        (.. (if app (.. (app:name) " ") "") "(full screen)"))))

(defn window-names
  "The apps with windows on SPACE, for annotations."
  [space by-id]
  (->> (space-windows space by-id)
       (keep (fn [win] (some-> (win:application) (: :name))))
       (distinct)
       (str.join ", ")))

(defn list-spaces
  "Pick a Space from every Space on every screen, most recently shown first
  and the current one last; Spaces not shown since loading follow in Mission
  Control's order."
  []
  (let [focused (hs.spaces.focusedSpace)
        by-id (windows-by-id)
        rank (into {} (map-indexed (fn [i space] [space (+ i 1)]) (deref recent)))
        candidates (map-indexed
                    (fn [i space]
                      {:text (.. (space-name space by-id)
                                 (if (= space focused) " (current)" ""))
                       :annotation (window-names space by-id)
                       : space
                       :order (if (= space focused) math.huge
                                  (or (. rank space)
                                      (+ recent-limit i 1)))})
                    (mapcat screen-spaces (hs.screen.allScreens)))]
    (minibuffer.completing-read
     "Switch to Space: " (sort-by #$1.order candidates)
     {:on-accept (fn [c] (when c (goto-space c.space)))})))

(defn new-space
  "Add a desktop to the focused screen and show it."
  []
  (let [screen (hs.screen.mainScreen)
        (ok err) (hs.spaces.addSpaceToScreen screen false)]
    (if (not ok)
        (minibuffer.message (.. "Can't add a desktop: " (tostring err)))
        (let [all (desktops screen)]
          (minibuffer.message (.. "Added Desktop " (length all)))
          ;; The Dock needs a moment before the new desktop can be switched to.
          (stop-timer!)
          (reset! timer (hs.timer.doAfter 0.5 #(goto-space (last all))))))))

(defn close-space
  "Close the current desktop after asking; macOS moves its windows to another
  desktop. Shows the desktop to its left (or right) first, as a Space can't be
  removed while shown."
  []
  (let [space (hs.spaces.focusedSpace)
        all (desktops)
        n (position all space)]
    (cond
      (not n) (minibuffer.message "Only desktops can be closed")
      (= (length all) 1) (minibuffer.message "Can't close the only desktop")
      :else
      (minibuffer.y-or-n-p
       (.. "Close Desktop " n "?")
       (fn []
         (let [target (. all (if (> n 1) (- n 1) (+ n 1)))]
           (goto-space target)
           (let [waited (atom 0)]
             (stop-timer!)
             (reset!
              timer
              (hs.timer.doEvery
               0.2
               (fn []
                 (swap! waited #(+ $1 0.2))
                 (cond
                   (= (hs.spaces.focusedSpace) target)
                   (do
                     (: (deref timer) :stop)
                     ;; Wait for the slide to finish.
                     (hs.timer.doAfter
                      0.5
                      #(let [(ok err) (hs.spaces.removeSpace space false)]
                         (minibuffer.message
                          (if ok (.. "Closed Desktop " n)
                              (.. "Can't close Desktop " n ": "
                                  (tostring err)))))))

                   (>= (deref waited) 5)
                   (do
                     (: (deref timer) :stop)
                     (minibuffer.message "Couldn't leave the desktop")))))))))))))

(defn init []
  (reset! recent (or (hs.settings.get recent-key) []))
  (visit (hs.spaces.focusedSpace))
  (reset! watcher (hs.spaces.watcher.new
                   (fn []
                     (let [space (hs.spaces.focusedSpace)]
                       (when (not= space (first (deref recent)))
                         (visit space))))))
  (: (deref watcher) :start)
  (deref watcher))

(def exports
  {: init
   : history-count
   : clear-history
   : goto-space
   : goto-space-number
   : space-left
   : space-right
   : last-space
   : list-spaces
   : new-space
   : close-space})

(doseq [n (range 1 10)]
  (assoc! exports (.. "goto-space-" n) #(goto-space-number n)))

exports
