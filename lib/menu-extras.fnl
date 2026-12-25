"
macOS's own menu bar items (menu extras) such as the clock, Control Center,
Now Playing and Focus, by their AXIdentifier (com.apple.menuextra.*).

Control Center owned them up to macOS 26; from macOS 27 MenuBarAgent does, and
each sits inside a group (an AXHostingView) rather than directly in the bar.
"

(require-macros :lib.clojure)
(ns lib.menu-extras
  (:require [lib.core :refer [some boolean]]))

(def owners [:com.apple.MenuBarAgent :com.apple.controlcenter])

(defn ax [element attribute]
  (let [(ok value) (pcall #(: element :attributeValue attribute))]
    (when ok value)))

(defn extras-bar [bundle-id]
  (some-> (hs.application.get bundle-id)
          (hs.axuielement.applicationElement)
          (ax :AXExtrasMenuBar)))

(defn find-below [element id depth]
  (some (fn [child]
          (if (= (ax child :AXIdentifier) id) child
              (< depth 3) (find-below child id (+ depth 1))))
        (ax element :AXChildren)))

(defn find
  "The menu extra with identifier ID, or nil when it isn't in the menu bar."
  [id]
  (some #(some-> (extras-bar $1) (find-below id 0)) owners))

(defn readable?
  "Whether a menu extras bar can be read at all, so a missing item means it
  isn't shown rather than that macOS hid them from us."
  []
  (boolean (some extras-bar owners)))

{: find : readable?}
