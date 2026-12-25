"
The commands of System Settings › Keyboard › Keyboard Shortcuts, runnable
from Hammerspoon whether or not they have a shortcut and whether or not it is
enabled.

The list comes from System Settings' own table in KeyboardSettings.appex, so
it follows the installed macOS and its language. Each command is a symbolic
hotkey. `run` temporarily binds it to a spare chord through the private CGS
API (called from JavaScript for Automation), posts that chord, then restores
the user's binding. These changes live in the WindowServer only; the
preferences are never written.

`execute` reads a command in the minibuffer, annotated with its category and
current shortcut. The Services of the frontmost app are offered too, since
they make up the Services category. App Shortcuts are ordinary menu items,
which `hints:search` already finds.
"

(require-macros :lib.clojure)
(ns system-shortcuts
  (:require [lib.minibuffer :as minibuffer]
            [lib.which-key :as which-key]
            [lib.core :refer [some find-first filter remove keep map mapcat
                              map-indexed concat take reduce count vals
                              includes? atom deref reset! swap! assoc dissoc]]
            [lib.string :as str]))

(def log (hs.logger.new "system-shortcuts.fnl" "info"))

(def resources
       "/System/Library/ExtensionKit/Extensions/KeyboardSettings.appex/Contents/Resources/")

;; Hyper-fn-F19: a chord nothing else uses.
(def spare-keycode 80)
(def spare-flags {:ctrl true :alt true :shift true :cmd true :fn true})
(def spare-mask (+ 0x40000 0x80000 0x20000 0x100000 0x800000))
(def restore-delay 0.25)

;; Entries for hardware this config doesn't run on.
(def skipped-identifiers {:touchbar.save-capture-as-file true
                            :touchbar.save-capture-to-clipboard true
                            :TrackpadHandwriting true})

(def cgs-prelude
       "ObjC.bindFunction('CGSIsSymbolicHotKeyEnabled', ['bool', ['int']]);
ObjC.bindFunction('CGSSetSymbolicHotKeyEnabled', ['int', ['int', 'bool']]);
ObjC.bindFunction('CGSGetSymbolicHotKeyValue',
  ['int', ['int', 'unsigned short *', 'unsigned short *', 'unsigned int *']]);
ObjC.bindFunction('CGSSetSymbolicHotKeyValue',
  ['int', ['int', 'unsigned short', 'unsigned short', 'unsigned int']]);
function get(id) {
  var c = Ref(), k = Ref(), m = Ref();
  $.CGSGetSymbolicHotKeyValue(id, c, k, m);
  return {enabled: $.CGSIsSymbolicHotKeyEnabled(id), char: c[0], key: k[0],
          mods: m[0]};
}
function set(id, v) {
  $.CGSSetSymbolicHotKeyValue(id, v.char, v.key, v.mods);
  $.CGSSetSymbolicHotKeyEnabled(id, v.enabled);
}
")

(defn cgs
  "Run BODY after `cgs-prelude`, returning its value decoded from JSON."
  [body]
  (let [(ok result raw) (hs.osascript.javascript (.. cgs-prelude body))]
    (if ok
        (hs.json.decode result)
        (log.e "CGS call failed:" (hs.inspect raw)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The table of commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn read-plist [path]
  (when-let [file (io.open path)]
    (let [text (file:read :a)]
      (file:close)
      (hs.plist.readString text))))

(defn localizations
  "Names in the user's language, e.g. All windows → Mission Control."
  []
  (let [tables (or (hs.plist.read (.. resources "DefaultShortcutsTable.loctable"))
                   {})
        langs (map #(str.replace $1 "-" "_")
                   (hs.host.locale.preferredLanguages))]
    (or (some (fn [lang]
                (or (. tables lang) (. tables (lang:match "^[^_]+"))))
              langs)
        tables.en
        {})))

(defn user-space-count []
  (reduce (fn [n spaces]
            (+ n (count (filter #(= (hs.spaces.spaceType $1) :user) spaces))))
          0
          (vals (or (hs.spaces.allSpaces) {}))))

(defn load-commands []
  (let [names (localizations)]
    (fn name-of [entry]
      (let [raw (entry.name:gsub "^DO_NOT_LOCALIZE: " "")]
        (or (. names raw) raw)))
    (fn walk [entries category]
      (mapcat (fn [entry]
                (cond (. skipped-identifiers entry.identifier) []
                      entry.elements
                      (walk entry.elements
                            (if (or (not category) (= category (name-of entry)))
                                (or category (name-of entry))
                                (.. category " › " (name-of entry))))
                      entry.sybmolichotkey [{:id entry.sybmolichotkey
                                             :name (name-of entry)
                                             :category category}]
                      :else []))
              entries))
    (let [listed (walk (or (read-plist (.. resources "en.lproj/DefaultShortcutsTable.xml"))
                           [])
                       nil)
          spaces (or (read-plist (.. resources "DefaultSpacesShortcuts.xml"))
                     [])
          mission-control (or (. names "Expose and Spaces") "Mission Control")]
      (concat listed
              (map (fn [entry]
                     {:id entry.sybmolichotkey
                      :name (name-of entry)
                      :category mission-control
                      :space true})
                   spaces)))))

(def cache (atom nil))

(defn commands
  "Every command as {:id :name :category}, in System Settings' order."
  []
  (when-not (deref cache)
    (reset! cache (load-commands)))
  ;; Like System Settings, only offer the desktops that exist. Their commands
  ;; come last.
  (let [desktops (user-space-count)]
    (concat (remove #(. $1 :space) (deref cache))
            (take desktops (filter #(. $1 :space) (deref cache))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Running commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Original bindings of the commands whose spare binding is still in place.
(def pending (atom {}))

(defn post-spare-chord []
  (let [event hs.eventtap.event]
    (doseq [down? [true false]]
      (: (doto (event.newKeyEvent spare-keycode down?)
           (: :setFlags spare-flags))
         :post))))

(defn restore [id]
  (when-let [p (. (deref pending) id)]
    (swap! pending dissoc id)
    (: p.timer :stop)
    (cgs (string.format "set(%d, %s); %s" id (hs.json.encode p.saved) "'{}'"))))

(defn run
  "Run the symbolic hotkey ID as if its shortcut had been pressed."
  [id]
  (let [saved (if (. (deref pending) id)
                  (. (deref pending) id :saved)
                  (cgs (string.format "var saved = get(%d);
                                       set(%d, {enabled: true, char: 65535,
                                                key: %d, mods: %d});
                                       JSON.stringify(saved)"
                                      id id spare-keycode spare-mask)))]
    (if (not saved)
        (minibuffer.message "Could not run the shortcut")
        (do
          (when (. (deref pending) id)
            (: (. (deref pending) id :timer) :stop))
          (swap! pending assoc id
                 {: saved
                  :timer (hs.timer.doAfter restore-delay #(restore id))})
          (post-spare-chord)))))

(defn find-command [name]
  (let [name (name:lower)]
    (find-first #(= ($1.name:lower) name) (commands))))

(defn action
  "An action running the command called NAME, for config.fnl."
  [name]
  (fn []
    (if-let [c (find-command name)]
      (run c.id)
      (minibuffer.message (.. "No such shortcut: " name)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reading a command in the minibuffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def plain-keys {:space true :tab true :return true :escape true :delete true
                 :left true :right true :up true :down true})

(defn describe-binding
  "A binding read through CGS in Emacs notation, e.g. C-<f2>; nil if unset."
  [value]
  (when-let [key (and value (not= value.key 65535) (. hs.keycodes.map value.key))]
    (let [mods (keep (fn [[bit mod]]
                       (when (not= 0 (band value.mods bit)) mod))
                     [[0x40000 :ctrl] [0x80000 :alt] [0x20000 :shift]
                      [0x100000 :cmd]])
          ;; Function and arrow keys always carry the fn flag.
          fn-key? (and (not= 0 (band value.mods 0x800000))
                       (= (length key) 1))
          key (if (and (> (length key) 1) (not (. plain-keys key)))
                  (.. "<" key ">")
                  key)]
      (.. (if fn-key? "fn-" "") (which-key.emacs-key mods key)))))

(defn bindings [ids]
  (or (cgs (.. "JSON.stringify(" (hs.json.encode ids) ".map(get))")) []))

(defn ax-children [element]
  (or (: element :attributeValue :AXChildren) []))

(defn service-items
  "The enabled services in the submenu of the menu ITEM."
  [item]
  (let [submenu (. (ax-children item) 1)]
    (keep (fn [service]
            (let [title (: service :attributeValue :AXTitle)]
              (when (and (= (type title) :string) (not= title "")
                         (: service :attributeValue :AXEnabled)
                         (= 0 (length (ax-children service))))
                {: title :element service})))
          (if submenu (ax-children submenu) []))))

(defn services-menu-items
  "Enabled items of the frontmost app's Services menu."
  [services-name]
  (let [app (hs.application.frontmostApplication)
        bar (and app (: (hs.axuielement.applicationElement app)
                        :attributeValue :AXMenuBar))
        app-menu (and bar (. (ax-children bar) 2))
        menu (and app-menu (. (ax-children app-menu) 1))]
    (->> (if menu (ax-children menu) [])
         (filter #(includes? [services-name :Services]
                             (: $1 :attributeValue :AXTitle)))
         (mapcat service-items))))

(defn shortcuts
  "Every command as {:id :name :category :binding :enabled}, :binding being its
  current key in Emacs notation or nil when it has none."
  []
  (let [cmds (commands)
        current (bindings (map #(. $1 :id) cmds))]
    (map-indexed (fn [i c]
                   (let [value (. current (+ i 1))]
                     {:id c.id :name c.name :category c.category
                      :binding (describe-binding value)
                      :enabled (not (not (and value value.enabled)))}))
                 cmds)))

(defn candidates []
  (let [cmds (commands)
        current (bindings (map #(. $1 :id) cmds))
        listed (map-indexed
                (fn [i c]
                  (let [value (. current (+ i 1))
                        binding (describe-binding value)
                        shortcut (cond (and binding value.enabled) binding
                                       binding (.. binding " (off)")
                                       :else "")]
                    {:text c.name
                     :annotation (.. c.category (if (= shortcut "") "" "  ")
                                     shortcut)
                     :command c}))
                cmds)
        services-name (or (. (localizations) :Services) :Services)]
    (concat listed
            (map (fn [s]
                   {:text s.title
                    :annotation services-name
                    :service s.element})
                 (services-menu-items services-name)))))

(defn accept [candidate input]
  (cond (not candidate)
        (when (not= input "") (minibuffer.message (.. "No shortcut " input)))
        candidate.command (run candidate.command.id)
        candidate.service
        (when-not (pcall #(: candidate.service :performAction :AXPress))
          (minibuffer.message (.. "Could not run " candidate.text)))))

(defn execute
  "Read a Keyboard Shortcuts command or a Service in the minibuffer and run it."
  []
  (minibuffer.completing-read "Shortcut: " nil {:on-accept accept})
  (hs.timer.doAfter 0.01
                    #(when (minibuffer.active?)
                       (minibuffer.set-collection (candidates)))))

{: commands
 : shortcuts
 : run
 : action
 : execute}
