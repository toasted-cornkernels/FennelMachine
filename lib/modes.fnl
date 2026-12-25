"
Emacs-style major modes for macOS applications.

A mode ties an application (matched by bundle id) to a keymap. The keymap is a
prefix trie in the same shape as the modal menus in config.fnl: nodes with
:items are named prefixes, nodes with :command are leaves that reference a
command in the global command registry.

  {:id :safari-mode
   :title :Safari
   :bundle-ids [:com.apple.Safari]
   :commands (. (require :safari) :commands)
   :keymap [{:key :l :title :address :command :safari.focus-address}
            {:key :t :title :toolbar
             :items [{:key :s :title :show :command :safari.toolbar.show}]}]}

Commands are {:title str :fn (fn [app] ...)} tables keyed by a dotted id. They
receive the application they act on and can be run without a key sequence via
execute-command.

`Cmd-Shift-,` (local-leader) resolves the frontmost app once, at entry, and opens
its keymap through lib.modal, which handles display, Back and Escape.
"
(require-macros :lib.clojure)
(ns lib.modes
  (:require [lib.core :refer [atom deref swap! reset! concat conj conj! includes?
                              filter remove find-first map merge reduce some
                              every? first rest seq get assoc vals sort-by]]
            [lib.string :as str]
            [lib.modal :as modal]
            [lib.which-key :as which-key]))

(def log (hs.logger.new "modes.fnl" "info"))

(def leader-path "Cmd-Shift-,")

(def modes (atom []))
(def commands (atom {}))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn notify
  "Show MESSAGE after any pending modal cleanup has closed existing alerts."
  [message]
  (hs.timer.doAfter 0 #(alert message)))

(defn mode-by-id
  [id]
  (find-first #(= $1.id id) (deref modes)))

(defn mode-for-app
  [app]
  (let [bundle-id (: app :bundleID)]
    (find-first #(includes? $1.bundle-ids bundle-id) (deref modes))))

(defn running-app
  [mode]
  (some #(first (hs.application.applicationsForBundleID $1))
        mode.bundle-ids))

(defn check-keymap
  [mode nodes]
  (doseq [node nodes]
    (cond
      node.items
      (check-keymap mode node.items)

      (not (get (deref commands) node.command))
      (log.wf "%s: key %s references unknown command %s"
              mode.id node.key (tostring node.command)))))

(defn register-mode
  "Add MODE and its commands to the registry, replacing a mode with its id."
  [mode]
  (swap! modes #(conj (remove (fn [registered] (= registered.id mode.id)) $1)
                      mode))
  (doseq [[id command] (or mode.commands {})]
    (when-let [existing (get (deref commands) id)]
      (when (not= existing.mode mode.id)
        (log.wf "Command %s from %s overrides %s"
                id mode.id existing.mode)))
    (swap! commands assoc id (merge command {: id :mode mode.id})))
  (check-keymap mode (or mode.keymap [])))

(defn execute-command
  "
  Run the command registered as ID against APP, defaulting to the running
  application of the command's mode. Reports failures instead of raising.
  "
  [id app]
  (let [command (get (deref commands) id)
        app (or app (and command (running-app (mode-by-id command.mode))))]
    (cond
      (not command)
      (notify (.. "Unknown command: " (tostring id)))

      (not app)
      (notify (.. id ": application is not running"))

      :else
      (let [(ok err) (pcall command.fn app)]
        (when-not ok
          (log.ef "%s failed: %s" id err)
          (notify (.. id " failed")))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Command helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn expand-path
  "All concrete menu paths of PATH, whose elements may list alternative titles."
  [path]
  (reduce (fn [paths part]
            (let [alternatives (if (= (type part) :table) part [part])]
              (forv [prefix paths
                     title alternatives]
                (conj prefix title))))
          [[]]
          path))

(defn menu-path->string
  [path]
  (str.join " → " (map #(if (= (type $1) :table) (str.join "/" $1) $1) path)))

(defn menu-item
  "
  Returns a command fn that selects the menu item at PATH, e.g.
  [\"View\" \"Customize Toolbar…\"]. An element may be a list of alternative
  titles for items that are renamed with their state, such as
  [\"View\" [\"Show Sidebar\" \"Hide Sidebar\"]]; whichever exists is selected,
  so such a command toggles. Checkbox items toggle as well.
  "
  [path]
  (fn [app]
    (let [found (->> (expand-path path)
                     (map (fn [p] {:path p :item (: app :findMenuItem p)}))
                     (filter #$1.item))
          enabled (find-first #$1.item.enabled found)]
      (cond
        enabled
        (: app :selectMenuItem enabled.path)

        (= (length found) 0)
        (notify (.. "Menu item not found: " (menu-path->string path)))

        :else
        (notify (.. "Unavailable now: " (menu-path->string path)))))))

(defn menu-item-matching
  "
  Like menu-item for an item under the menu PARENT whose title embeds the
  selection, e.g. Copy “notes.txt” as Pathname. Selects the first enabled item
  whose title matches the Lua PATTERN, e.g. \"^Copy “.*” as Pathname$\".
  "
  [parent pattern]
  (fn [app]
    (let [items (reduce (fn [items title]
                          (?. (find-first #(= $1.AXTitle title) (or items []))
                              :AXChildren 1))
                        (: app :getMenuItems)
                        parent)
          matches (filter #(string.find (or $1.AXTitle "") pattern)
                          (or items []))
          enabled (find-first #$1.AXEnabled matches)
          where (.. (menu-path->string parent) " → " pattern)]
      (cond
        enabled
        (: app :selectMenuItem (conj parent enabled.AXTitle))

        (= (length matches) 0)
        (notify (.. "Menu item not found: " where))

        :else
        (notify (.. "Unavailable now: " where))))))

(defn find-element
  "Depth-first search of an AX element tree. Returns the first match or nil."
  [root pred]
  (if (pred root)
      root
      (some #(find-element $1 pred)
            (or (: root :attributeValue :AXChildren) []))))

(defn press-button
  "
  Returns a command fn that sends AXPress to the button whose AXDescription is
  DESCRIPTION in the app's focused window.
  "
  [description]
  (fn [app]
    (let [window (: app :focusedWindow)
          button (and window
                      (find-element
                       (hs.axuielement.windowElement window)
                       #(and (= (: $1 :attributeValue :AXRole) :AXButton)
                             (= (: $1 :attributeValue :AXDescription)
                                description))))]
      (if button
          (: button :performAction :AXPress)
          (notify (.. "Button not found: " description))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Undefined keys
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

"
hs.hotkey.modal only captures bound keys, so any other key would reach the
application while a mode menu is open. Like an undefined key in an Emacs prefix
map, an unbound key cancels the sequence instead: plain keys are swallowed and
Cmd chords pass through so shortcuts like Cmd-, keep working.
"

(def modifiers [:cmd :alt :shift :ctrl])
(def cancel-keys [{:key :escape :action :cancel}
                    {:mods [:ctrl] :key "[" :action :cancel}
                    {:mods [:ctrl] :key :g :action :back}])

(defn event->chord
  [event]
  (let [flags (: event :getFlags)]
    {:key (. hs.keycodes.map (: event :getKeyCode))
     :mods (filter #(. flags $1) modifiers)}))

(defn same-mods?
  [a b]
  (and (= (length a) (length b))
       (every? #(includes? b $1) a)))

(defn bound?
  [items chord]
  (find-first #(and (or $1.action $1.items)
              (= (string.lower (tostring $1.key)) chord.key)
              (same-mods? (or $1.mods []) chord.mods))
        (concat items cancel-keys)))

(defn format-chord
  [{: key : mods}]
  (which-key.emacs-key mods key))

(defn guard-undefined-keys
  "Returns :enter and :exit lifecycle hooks guarding a menu's key sequence."
  [path items]
  (let [tap (atom nil)]
    {:enter (fn []
              (reset! tap
                      (hs.eventtap.new
                       [hs.eventtap.event.types.keyDown]
                       (fn [event]
                         (let [chord (event->chord event)]
                           (if (bound? items chord)
                               false
                               (do
                                 (hs.timer.doAfter 0 modal.deactivate-modal)
                                 (if (includes? chord.mods :cmd)
                                     false
                                     (do
                                       (notify (.. path " " (format-chord chord)
                                                   " is undefined"))
                                       true))))))))
              (: (deref tap) :start))
     :exit (fn []
             (when-let [t (deref tap)]
               (: t :stop)
               (reset! tap nil)))}))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Keymap -> modal menu
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn pad
  [str width]
  (.. str (string.rep " " (- width (length str)))))

(defn node->item
  "Title shown in the leader alert, derived from the trie and the registry."
  [node width]
  (if node.items
      (.. "+" node.title)
      (let [command (get (deref commands) node.command)]
        (.. (pad node.title width) "  "
            (if command command.title "(undefined command)")))))

(defn keymap->menu
  "
  Convert keymap NODE into a lib.modal menu. Leaves run their command against
  APP, the application resolved when the local leader was entered.
  "
  [mode app node path trail]
  (let [width (reduce #(math.max $1 (length $2.title)) 0 node.items)
        items (map (fn [child]
                     (if child.items
                         (keymap->menu mode app child
                                       (.. path " " child.key)
                                       (conj trail child.title))
                         {:key child.key
                          :mods child.mods
                          :title (node->item child width)
                          :command child.command
                          :repeatable child.repeatable
                          :action #(execute-command child.command app)}))
                   node.items)
        menu-items (concat [{:key "" :title (str.join " › " trail)}] items)
        guard (guard-undefined-keys path menu-items)]
    {:key node.key
     :mods node.mods
     :title (node->item node width)
     :mode mode.id
     :items menu-items
     :enter guard.enter
     :exit guard.exit}))

(defn local-leader
  "
  Menu resolver for the local leader, `Cmd-Shift-,`. Returns the frontmost application's mode
  keymap as a modal menu, or nil (after notifying, unless ?QUIET) when it has
  no mode.
  "
  [?quiet]
  (let [app (hs.application.frontmostApplication)
        mode (and app (mode-for-app app))]
    (if mode
        (keymap->menu mode app {:title mode.id :items mode.keymap}
                      leader-path [mode.id])
        (when-not ?quiet
          (notify (if app
                      (.. "No mode for " (: app :name)
                          " (" (tostring (: app :bundleID)) ")")
                      "No frontmost application"))
          nil))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Introspection
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn walk-keymap
  "Call (f keys node) for every node of a keymap trie, depth-first."
  [nodes keys f]
  (doseq [node nodes]
    (let [keys (conj keys (which-key.emacs-key node.mods node.key))]
      (f keys node)
      (when node.items
        (walk-keymap node.items keys f)))))

(defn describe-mode
  "
  Return a description of mode ?ID (default: the frontmost app's mode) listing
  every key sequence, prefix name and command.
  "
  [?id]
  (let [app (hs.application.frontmostApplication)
        mode (if ?id (mode-by-id ?id) (and app (mode-for-app app)))]
    (if-not mode
        "No mode"
        (let [rows []]
          (walk-keymap mode.keymap []
                       (fn [keys node]
                         (conj!
                          rows
                          [(str.join " " (concat [leader-path] keys))
                           (if node.items (.. "+" node.title) node.command)
                           (if node.items
                               ""
                               (or (?. (deref commands) node.command :title)
                                   "(undefined command)"))])))
          (let [width (fn [i]
                        (reduce #(math.max $1 (length (. $2 i))) 0 rows))
                keys-width (width 1)
                command-width (width 2)]
            (str.join "\n"
                  (concat [(.. mode.id " (" (str.join ", " mode.bundle-ids) ")")]
                          (map (fn [[keys command title]]
                                 (.. "  " (pad keys keys-width)
                                     "  " (pad command command-width)
                                     "  " title))
                               rows))))))))

(defn describe-key
  "Return the keymap node bound to KEYS, e.g. [:t :s], in mode MODE-ID."
  [mode-id keys]
  (loop [nodes (?. (mode-by-id mode-id) :keymap)
         node nil
         keys keys]
    (if (and nodes (seq keys))
        (let [found (find-first #(= $1.key (first keys)) nodes)]
          (recur (and found found.items) found (rest keys)))
        node)))

(defn list-commands
  "Return all registered commands sorted by id."
  []
  (sort-by #(. $1 :id) (vals (deref commands))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialization
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn init
  "Register the modes listed under :modes in config.fnl."
  [config]
  (doseq [mode (or config.modes [])]
    (register-mode mode))
  nil)

{: init
 : register-mode
 : execute-command
 : local-leader
 : menu-item
 : menu-item-matching
 : notify
 : press-button
 : describe-mode
 : describe-key
 : list-commands
 :all-modes (fn [] (deref modes))}
