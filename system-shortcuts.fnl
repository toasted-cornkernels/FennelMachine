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
(local minibuffer (require :lib.minibuffer))
(local which-key (require :lib.which-key))
(local {: some
        : find-first
        : filter
        : remove
        : keep
        : map
        : mapcat
        : map-indexed
        : concat
        : take
        : reduce
        : count
        : vals
        : includes?
        : atom
        : deref
        : reset!
        : swap!
        : assoc
        : dissoc} (require :lib.core))

(local str (require :lib.string))

(local log (hs.logger.new :system-shortcuts.fnl :info))

(local resources
       :/System/Library/ExtensionKit/Extensions/KeyboardSettings.appex/Contents/Resources/)

;; Hyper-fn-F19: a chord nothing else uses.
(local spare-keycode 80)
(local spare-flags {:ctrl true :alt true :shift true :cmd true :fn true})
(local spare-mask (+ 0x40000 0x80000 0x20000 0x100000 0x800000))
(local restore-delay 0.25)

;; Entries for hardware this config doesn't run on.
(local skipped-identifiers
       {:touchbar.save-capture-as-file true
        :touchbar.save-capture-to-clipboard true
        :TrackpadHandwriting true})

(local cgs-prelude "ObjC.bindFunction('CGSIsSymbolicHotKeyEnabled', ['bool', ['int']]);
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

(fn cgs [body]
  "Run BODY after `cgs-prelude`, returning its value decoded from JSON."
  (let [(ok result raw) (hs.osascript.javascript (.. cgs-prelude body))]
    (if ok
        (hs.json.decode result)
        (log.e "CGS call failed:" (hs.inspect raw)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The table of commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn read-plist [path]
  (when-let [file (io.open path)]
            (let [text (file:read :a)]
              (file:close)
              (hs.plist.readString text))))

(fn localizations []
  "Names in the user's language, e.g. All windows → Mission Control."
  (let [tables (or (hs.plist.read (.. resources :DefaultShortcutsTable.loctable))
                   {})
        langs (map #(str.replace $1 "-" "_")
                   (hs.host.locale.preferredLanguages))]
    (or (some (fn [lang]
                (or (. tables lang) (. tables (lang:match "^[^_]+"))))
              langs) tables.en {})))

(fn user-space-count []
  (reduce (fn [n spaces]
            (+ n (count (filter #(= (hs.spaces.spaceType $1) :user) spaces))))
          0 (vals (or (hs.spaces.allSpaces) {}))))

(fn load-commands []
  (let [names (localizations)]
    (fn name-of [entry]
      (let [raw (entry.name:gsub "^DO_NOT_LOCALIZE: " "")]
        (or (. names raw) raw)))

    (fn walk [entries category]
      (mapcat (fn [entry]
                (if (. skipped-identifiers entry.identifier) [] entry.elements
                    (walk entry.elements
                          (if (or (not category) (= category (name-of entry)))
                              (or category (name-of entry))
                              (.. category " › " (name-of entry))))
                    entry.sybmolichotkey
                    [{:id entry.sybmolichotkey
                      :name (name-of entry)
                      : category}] [])) entries))

    (let [listed (walk (or (read-plist (.. resources
                                           :en.lproj/DefaultShortcutsTable.xml))
                           []) nil)
          spaces (or (read-plist (.. resources :DefaultSpacesShortcuts.xml)) [])
          mission-control (or (. names "Expose and Spaces") "Mission Control")]
      (concat listed (map (fn [entry]
                            {:id entry.sybmolichotkey
                             :name (name-of entry)
                             :category mission-control
                             :space true}) spaces)))))

(local cache (atom nil))

(fn commands []
  "Every command as {:id :name :category}, in System Settings' order."
  (when (not (deref cache))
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
(local pending (atom {}))

(fn post-spare-chord []
  (let [event hs.eventtap.event]
    (doseq [down? [true false]] (: (doto (event.newKeyEvent spare-keycode down?)
                                     (: :setFlags spare-flags))
                                   :post))))

(fn restore [id]
  (when-let [p (. (deref pending) id)] (swap! pending dissoc id)
            (: p.timer :stop)
            (cgs (string.format "set(%d, %s); %s" id (hs.json.encode p.saved)
                                "'{}'"))))

(fn run [id]
  "Run the symbolic hotkey ID as if its shortcut had been pressed."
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

(fn find-command [name]
  (let [name (name:lower)]
    (find-first #(= ($1.name:lower) name) (commands))))

(fn action [name]
  "An action running the command called NAME, for config.fnl."
  (fn []
    (if-let [c (find-command name)] (run c.id)
            (minibuffer.message (.. "No such shortcut: " name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reading a command in the minibuffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local plain-keys {:space true
                   :tab true
                   :return true
                   :escape true
                   :delete true
                   :left true
                   :right true
                   :up true
                   :down true})

(fn describe-binding [value]
  "A binding read through CGS in Emacs notation, e.g. C-<f2>; nil if unset."
  (when-let [key
             (and value (not= value.key 65535) (. hs.keycodes.map value.key))]
            (let [mods (keep (fn [[bit mod]]
                               (when (not= 0 (band value.mods bit)) mod))
                             [[0x40000 :ctrl]
                              [0x80000 :alt]
                              [0x20000 :shift]
                              [0x100000 :cmd]])
                  ;; Function and arrow keys always carry the fn flag.
                  fn-key? (and (not= 0 (band value.mods 0x800000))
                               (= (length key) 1))
                  key (if (and (> (length key) 1) (not (. plain-keys key)))
                          (.. "<" key ">")
                          key)]
              (.. (if fn-key? :fn- "") (which-key.emacs-key mods key)))))

(fn bindings [ids]
  (or (cgs (.. "JSON.stringify(" (hs.json.encode ids) ".map(get))")) []))

(fn ax-children [element]
  (or (: element :attributeValue :AXChildren) []))

(fn service-items [item]
  "The enabled services in the submenu of the menu ITEM."
  (let [submenu (. (ax-children item) 1)]
    (keep (fn [service]
            (let [title (: service :attributeValue :AXTitle)]
              (when (and (= (type title) :string) (not= title "")
                         (: service :attributeValue :AXEnabled)
                         (= 0 (length (ax-children service))))
                {: title :element service})))
          (if submenu (ax-children submenu) []))))

(fn services-menu-items [services-name]
  "Enabled items of the frontmost app's Services menu."
  (let [app (hs.application.frontmostApplication)
        bar (and app (: (hs.axuielement.applicationElement app) :attributeValue
                        :AXMenuBar))
        app-menu (and bar (. (ax-children bar) 2))
        menu (and app-menu (. (ax-children app-menu) 1))]
    (->> (if menu (ax-children menu) [])
         (filter #(includes? [services-name :Services]
                             (: $1 :attributeValue :AXTitle)))
         (mapcat service-items))))

(fn shortcuts []
  "Every command as {:id :name :category :binding :enabled}, :binding being its
  current key in Emacs notation or nil when it has none."
  (let [cmds (commands)
        current (bindings (map #(. $1 :id) cmds))]
    (map-indexed (fn [i c]
                   (let [value (. current (+ i 1))]
                     {:id c.id
                      :name c.name
                      :category c.category
                      :binding (describe-binding value)
                      :enabled (not (not (and value value.enabled)))}))
                 cmds)))

(fn candidates []
  (let [cmds (commands)
        current (bindings (map #(. $1 :id) cmds))
        listed (map-indexed (fn [i c]
                              (let [value (. current (+ i 1))
                                    binding (describe-binding value)
                                    shortcut (if (and binding value.enabled)
                                                 binding
                                                 binding
                                                 (.. binding " (off)")
                                                 "")]
                                {:text c.name
                                 :annotation (.. c.category
                                                 (if (= shortcut "") "" "  ")
                                                 shortcut)
                                 :command c})) cmds)
        services-name (or (. (localizations) :Services) :Services)]
    (concat listed (map (fn [s]
                          {:text s.title
                           :annotation services-name
                           :service s.element})
                        (services-menu-items services-name)))))

(fn accept [candidate input]
  (if (not candidate)
      (when (not= input "") (minibuffer.message (.. "No shortcut " input)))
      candidate.command
      (run candidate.command.id)
      candidate.service
      (when (not (pcall #(: candidate.service :performAction :AXPress)))
        (minibuffer.message (.. "Could not run " candidate.text)))))

(fn execute []
  "Read a Keyboard Shortcuts command or a Service in the minibuffer and run it."
  (minibuffer.completing-read "Shortcut: " nil {:on-accept accept})
  (hs.timer.doAfter 0.01
                    #(when (minibuffer.active?)
                       (minibuffer.set-collection (candidates)))))

{: commands : shortcuts : run : action : execute}
