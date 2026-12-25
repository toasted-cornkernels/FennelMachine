"
Named window layouts, like Emacs' desktop-save-mode: save where the windows
are, put them back later. Layouts live in hs.settings.

Windows are matched by app (bundle ID) and title; windows of the same app
whose titles changed take the remaining saved frames in order. Apps that
aren't running are skipped, not launched. Restoring can be undone with the
window menu's undo.
"
(require-macros :lib.clojure)
(ns layouts
  (:require [lib.core :refer [map remove keep find-first sort-by compare reverse
                              first second count get assoc dissoc assoc! conj!
                              constantly atom deref reset!]]
            [lib.string :as str]
            [lib.minibuffer :as minibuffer]
            [buffers :as buffers]
            [windows :as windows]))

(def settings-key :layouts)

;; The layout last saved or restored, for revert.
(def current (atom nil))

(defn all-layouts []
  (or (hs.settings.get settings-key) {}))

(defn store [layouts]
  (hs.settings.set settings-key layouts))

(defn rect-table [r]
  {:x r.x :y r.y :w r.w :h r.h})

(defn capture
  "The visible standard windows, frontmost first."
  []
  (keep (fn [w]
          (let [app (w:application)
                screen (w:screen)]
            (when (and app (app:bundleID) (not (w:isMinimized))
                       (not (app:isHidden)) (w:isStandard))
              {:bundle (app:bundleID)
               :app (app:name)
               :title (w:title)
               :frame (rect-table (w:frame))
               :screen (and screen (screen:getUUID))
               :unit (and screen (rect-table (screen:toUnitRect (w:frame))))})))
        (buffers.windows)))

(defn target-frame
  "ENTRY's frame on its screen, or scaled onto the main screen when that
  screen is gone."
  [entry]
  (if (or (not entry.screen) (hs.screen.find entry.screen))
      (hs.geometry.rect entry.frame)
      (: (hs.screen.mainScreen) :fromUnitRect (hs.geometry.rect entry.unit))))

(defn windows-by-bundle []
  (let [by-app {}]
    (doseq [w (buffers.windows)]
      (when-let [bundle (some-> (w:application) (: :bundleID))]
        (when (not (. by-app bundle)) (assoc! by-app bundle []))
        (conj! (. by-app bundle) w)))
    by-app))

(defn assign
  "Pair saved ENTRIES with current windows: exact titles first, then the
  remaining windows of each app in order."
  [entries]
  (let [by-app (windows-by-bundle)
        taken {}
        matched []
        claim (fn [entry pred]
                (when-let [w (find-first #(and (not (. taken ($1:id))) (pred $1))
                                         (get by-app entry.bundle []))]
                  (assoc! taken (w:id) true)
                  (conj! matched [entry w])
                  w))
        unmatched (remove (fn [e] (claim e #(= ($1:title) e.title))) entries)]
    (doseq [e unmatched]
      (claim e (constantly true)))
    matched))

(defn apply-layout [name]
  (if-let [layout (. (all-layouts) name)]
    (let [matched (assign layout.windows)
          wins (map second matched)]
      (windows.remember-frames wins)
      (doseq [[entry w] matched]
        (when (w:isMinimized) (w:unminimize))
        (w:setFrame (target-frame entry) 0))
      ;; Raise back to front so the saved stacking order returns.
      (doseq [[_ w] (reverse matched)]
        (w:raise))
      (when-let [[_ front] (first matched)]
        (front:focus))
      (reset! current name)
      (let [missing (- (count layout.windows) (count matched))]
        (minibuffer.message
         (.. "Restored " name
             (if (> missing 0)
                 (.. " (" missing " window" (if (= missing 1) "" "s")
                     " not open)")
                 "")))))
    (minibuffer.message (.. "No layout " name))))

(defn candidates []
  (let [layouts (all-layouts)
        names (sort-by #(or (. layouts $1 :saved) 0)
                       #(compare $2 $1)
                       (map first layouts))]
    (map (fn [name]
           (let [l (. layouts name)]
             {:text name
              :annotation (.. (length l.windows) " windows, "
                              (os.date "%Y-%m-%d %H:%M" l.saved))}))
         names)))

(defn write-layout [name]
  (let [layouts (all-layouts)
        wins (capture)]
    (store (assoc layouts name {:saved (os.time) :windows wins}))
    (reset! current name)
    (minibuffer.message (.. "Saved " name " (" (count wins) " windows)"))))

(defn save
  "Save the current window layout under a name; existing names are offered,
  and overwriting one asks first."
  []
  (minibuffer.completing-read
   "Save layout: " (candidates)
   {:on-accept
    (fn [candidate input]
      (let [name (if (str.blank? input)
                     (and candidate candidate.text)
                     (str.trim input))]
        (cond (not name) (minibuffer.message "No name given")
              (. (all-layouts) name)
              (minibuffer.y-or-n-p (.. "Overwrite layout " name "?")
                                   #(write-layout name))
              :else (write-layout name))))}))

(defn read-layout [prompt on-name]
  (let [cs (candidates)]
    (if (= 0 (count cs))
        (minibuffer.message "No saved layouts")
        (minibuffer.completing-read
         prompt cs
         {:on-accept #(when $1 (on-name $1.text))}))))

(defn restore
  "Move the open windows to a saved layout."
  []
  (read-layout "Restore layout: " apply-layout))

(defn delete
  "Delete a saved layout, after confirmation."
  []
  (read-layout "Delete layout: "
               (fn [name]
                 (minibuffer.y-or-n-p
                  (.. "Delete layout " name "?")
                  (fn []
                    (store (dissoc (all-layouts) name))
                    (when (= (deref current) name) (reset! current nil))
                    (minibuffer.message (.. "Deleted " name)))))))

(defn revert
  "Restore the layout last saved or restored again."
  []
  (if (deref current)
      (apply-layout (deref current))
      (minibuffer.message "No layout saved or restored yet")))

{: save : restore : delete : revert}
