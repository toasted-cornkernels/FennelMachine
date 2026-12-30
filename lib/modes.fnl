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

A mode may name a :parent mode it derives from, like Emacs' derived modes
(python-mode from prog-mode): it inherits the parent's keymap and minor modes,
and its own keys win. A parent with no :bundle-ids, like browser-mode, only
exists to be derived from.

A mode may list :minor-modes, {:title str :on? (fn [app] ...) :keymap [...]}
tables. The modeline shows the titles of those that are on after the mode's
own, e.g. `Safari Reader`, and the local leader adds their optional :keymap
over the mode's, as Emacs' minor-mode maps take precedence over the major
mode's. A minor mode has hooks, as Emacs' do, named after its title: Laftel's
are :laftel-mode-on-hook and :laftel-mode-off-hook, run with the app, and
:laftel-mode-hook, run with the app and whether it's on. Functions added to
them with lib.hooks' `add-hook` run when the minor mode turns on or off in its
app, whether or not the app is frontmost: they're checked when apps launch,
quit or switch, and when an app's window titles change, which is how a
browser shows that it navigated.

Instead of :on?, a minor mode can say when it's on with :when, the body of a
Datalog rule (lib/datalog.fnl) over config.fnl's :rules, with ?app bound to
the app: [[:shows :?app :laftel.net]].

Global minor modes, config.fnl's :global-minor-modes, are {:title :on?} tables
whose :on? takes no app: system states such as Do Not Disturb. Like Emacs'
global minor modes, their titles follow the local ones in the modeline. They
have hooks too, run without an app, and a :when, without ?app; as
nothing here watches what their :on? reads, the module that knows when it
changes calls `recheck-hooks`.

Commands are {:title str :fn (fn [app] ...)} tables keyed by a dotted id. They
receive the application they act on and can be run without a key sequence via
execute-command.

`Cmd-Shift-,` (local-leader) resolves the frontmost app once, at entry, and opens
its keymap through lib.modal, which handles display, Back and Escape.
"

(require-macros :lib.clojure)
(local {: atom
        : deref
        : swap!
        : reset!
        : concat
        : conj
        : conj!
        : includes?
        : filter
        : remove
        : find-first
        : map
        : merge
        : reduce
        : some
        : every?
        : first
        : rest
        : seq
        : get
        : assoc
        : vals
        : sort
        : sort-by
        : mapcat
        : butlast
        : reverse
        : keep
        : reduce-kv} (require :lib.core))

(local str (require :lib.string))
(local datalog (require :lib.datalog))
(local {: run-hooks : hooked? : define-hook} (require :lib.hooks))
(local modal (require :lib.modal))
(local which-key (require :lib.which-key))

(local log (hs.logger.new :modes.fnl :info))

(local leader-path "Cmd-Shift-,")

(local modes (atom []))
(local global-minor-modes (atom []))
(local rules (atom []))
(local commands (atom {}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn notify [message]
  "Show MESSAGE after any pending modal cleanup has closed existing alerts."
  (hs.timer.doAfter 0 #(alert message)))

(fn mode-by-id [id]
  (find-first #(= $1.id id) (deref modes)))

(fn mode-for-app [app]
  "The mode of APP, matched by bundle id, or nil."
  (when app
    (let [bundle-id (: app :bundleID)]
      (find-first #(includes? (or $1.bundle-ids []) bundle-id) (deref modes)))))

(fn lineage [mode]
  "MODE's ancestors and MODE itself, the root first."
  (loop [mode mode chain []]
        (if (or (not mode) (includes? chain mode) (> (length chain) 8))
            chain
            (recur (and mode.parent (mode-by-id mode.parent))
                   (concat [mode] chain)))))

(fn chord-id [node]
  (.. (str.join "-" (sort (or node.mods []))) ":" (tostring node.key)))

(fn merge-keymaps [base overrides]
  "BASE's nodes with OVERRIDES' layered over them: a node bound to the same
  chord replaces BASE's, except that two prefixes merge; new nodes come last."
  (let [by-chord (reduce #(assoc $1 (chord-id $2) $2) {} overrides)
        in-base (reduce #(assoc $1 (chord-id $2) true) {} base)]
    (concat (map (fn [node]
                   (let [over (. by-chord (chord-id node))]
                     (if (not over) node (and node.items over.items)
                         (assoc over :items
                                (merge-keymaps node.items over.items))
                         over))) base)
            (remove #(. in-base (chord-id $1)) overrides))))

(fn tag-keymap [nodes from]
  "NODES with each node's origin, FROM, recorded as :from."
  (map #(assoc $1 :from from :items (and $1.items (tag-keymap $1.items from)))
       nodes))

(fn minor-modes-of [mode]
  "MODE's minor modes, inherited ones first."
  (mapcat #(or $1.minor-modes []) (lineage mode)))

(fn active-minor-modes [app mode ?with-keymap]
  "MODE's minor modes that are on in APP; with ?WITH-KEYMAP, only those with a
  :keymap, sparing the cost of asking about the others."
  (filter #(and (or (not ?with-keymap) $1.keymap)
                (let [(ok? on?) (pcall $1.on? app)]
                  (and ok? on?))) (minor-modes-of mode)))

(fn active-global-minor-modes [?modes]
  "The global minor modes, or ?MODES, that are on. A mode whose :on? errors is
  off."
  (filter #(let [(ok? on?) (pcall $1.on?)]
             (and ok? on?)) (or ?modes (deref global-minor-modes))))

(fn keymap-of [mode ?minors]
  "MODE's keymap with its ancestors' beneath and the keymaps of the minor modes
  ?MINORS over it. Every node records where it came from as :from."
  (reduce merge-keymaps []
          (concat (map #(tag-keymap (or $1.keymap []) $1.id) (lineage mode))
                  (map #(tag-keymap (or $1.keymap [])
                                    (.. $1.title " minor mode"))
                       (or ?minors [])))))

(fn running-app [mode]
  (some #(first (hs.application.applicationsForBundleID $1))
        (or (?. mode :bundle-ids) [])))

(fn check-keymap [mode nodes]
  (doseq [node nodes]
         (if node.items
             (check-keymap mode node.items)
             (not (get (deref commands) node.command))
             (log.wf "%s: key %s references unknown command %s" mode.id
                     node.key (tostring node.command)))))

(fn with-when [rules minor ?global]
  "MINOR with an :on? asking whether its :when holds, if it has one, as the
  rule [:on ?app] alongside RULES, or [:on] when ?GLOBAL. A rule that doesn't
  check makes the minor mode off, as an error asking it does; both are logged."
  (if (not minor.when)
      minor
      (let [(ok? theory) (pcall datalog.theory
                                (conj rules
                                      (concat [(if ?global [:on] [:on :?app])]
                                              minor.when)))
            fail #(do
                    (log.ef "%s minor mode: %s" minor.title $1)
                    false)]
        (assoc minor :on?
               (if (not ok?)
                   #(fail theory)
                   (fn [app]
                     (let [(ok? on?) (pcall datalog.holds? theory
                                            (if ?global [:on] [:on app]))]
                       (if ok? on? (fail on?)))))))))

(fn hook-name [minor suffix]
  "The name of MINOR's hook ending in SUFFIX, as Emacs names them: the title in
  kebab case, then -mode and SUFFIX, so ClipPause's -on-hook is
  :clip-pause-mode-on-hook."
  (.. (string.lower (string.gsub minor.title "(%l)(%u)" "%1-%2")) :-mode suffix))

(fn define-minor-hooks [minor ?global]
  "Document MINOR's hooks, as Emacs' define-minor-mode does."
  (let [mode (.. minor.title " mode")
        with (if ?global "with no arguments"
                 "with the app, nil once it has quit")]
    (define-hook (hook-name minor :-on-hook)
      (.. "Hook run after " mode " turns on, " with "."))
    (define-hook (hook-name minor :-off-hook)
      (.. "Hook run after " mode " turns off, " with "."))
    (define-hook (hook-name minor :-hook)
      (.. "Hook run after " mode
          " turns on or off, after its -on-hook or -off-hook, " with
          ", and whether it's on."))))

(fn register-mode [mode]
  "Add MODE and its commands to the registry, replacing a mode with its id."
  (let [mode (if mode.minor-modes
                 (assoc mode :minor-modes
                        (map #(with-when (deref rules) $1) mode.minor-modes))
                 mode)]
    (swap! modes #(conj (remove (fn [registered] (= registered.id mode.id)) $1)
                        mode))
    (doseq [[id command] (or mode.commands {})]
           (when-let [existing (get (deref commands) id)]
                     (when (not= existing.mode mode.id)
                       (log.wf "Command %s from %s overrides %s" id mode.id
                               existing.mode)))
           (swap! commands assoc id (merge command {: id :mode mode.id})))
    (check-keymap mode (or mode.keymap []))
    (doseq [minor (or mode.minor-modes [])]
           (check-keymap mode (or minor.keymap [])) (define-minor-hooks minor))))

(fn execute-command [id app]
  "
  Run the command registered as ID against APP, defaulting to the running
  application of the command's mode. Reports failures instead of raising.
  "
  (let [command (get (deref commands) id)
        app (or app (and command (running-app (mode-by-id command.mode))))]
    (if (not command)
        (notify (.. "Unknown command: " (tostring id)))
        (not app)
        (notify (.. id ": application is not running"))
        (let [(ok err) (pcall command.fn app)]
          (when (not ok)
            (log.ef "%s failed: %s" id err)
            (notify (.. id " failed")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Command helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn expand-path [path]
  "All concrete menu paths of PATH, whose elements may list alternative titles."
  (reduce (fn [paths part]
            (let [alternatives (if (= (type part) :table) part [part])]
              (forv [prefix paths title alternatives] (conj prefix title))))
          [[]] path))

(fn menu-path->string [path]
  (str.join " → " (map #(if (= (type $1) :table) (str.join "/" $1) $1) path)))

(fn menu-item [path]
  "
  Returns a command fn that selects the menu item at PATH, e.g.
  [\"View\" \"Customize Toolbar…\"]. An element may be a list of alternative
  titles for items that are renamed with their state, such as
  [\"View\" [\"Show Sidebar\" \"Hide Sidebar\"]]; whichever exists is selected,
  so such a command toggles. Checkbox items toggle as well.
  "
  (fn [app]
    (let [found (->> (expand-path path)
                     (map (fn [p] {:path p :item (: app :findMenuItem p)}))
                     (filter #$1.item))
          enabled (find-first #$1.item.enabled found)]
      (if enabled
          (: app :selectMenuItem enabled.path)
          (= (length found) 0)
          (notify (.. "Menu item not found: " (menu-path->string path)))
          (notify (.. "Unavailable now: " (menu-path->string path)))))))

(fn key-stroke [mods key]
  "Returns a command fn that sends the chord MODS-KEY to the app, for commands
  that apps share by convention, such as Cmd-[ for back."
  (fn [app]
    (hs.eventtap.keyStroke mods key 0 app)))

(fn menu-item-matching [parent pattern]
  "
  Like menu-item for an item under the menu PARENT whose title embeds the
  selection, e.g. Copy “notes.txt” as Pathname. Selects the first enabled item
  whose title matches the Lua PATTERN, e.g. \"^Copy “.*” as Pathname$\".
  "
  (fn [app]
    (let [items (reduce (fn [items title]
                          (?. (find-first #(= $1.AXTitle title) (or items []))
                              :AXChildren 1))
                        (: app :getMenuItems) parent)
          matches (filter #(string.find (or $1.AXTitle "") pattern)
                          (or items []))
          enabled (find-first #$1.AXEnabled matches)
          where (.. (menu-path->string parent) " → " pattern)]
      (if enabled
          (: app :selectMenuItem (conj parent enabled.AXTitle))
          (= (length matches) 0)
          (notify (.. "Menu item not found: " where))
          (notify (.. "Unavailable now: " where))))))

(fn find-element [root pred]
  "Depth-first search of an AX element tree. Returns the first match or nil."
  (if (pred root)
      root
      (some #(find-element $1 pred)
            (or (: root :attributeValue :AXChildren) []))))

(fn press-button [description]
  "
  Returns a command fn that sends AXPress to the button whose AXDescription is
  DESCRIPTION in the app's focused window.
  "
  (fn [app]
    (let [window (: app :focusedWindow)
          button (and window
                      (find-element (hs.axuielement.windowElement window)
                                    #(and (= (: $1 :attributeValue :AXRole)
                                             :AXButton)
                                          (= (: $1 :attributeValue
                                                :AXDescription)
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

(local modifiers [:cmd :alt :shift :ctrl])
(local cancel-keys [{:key :escape :action :cancel}
                    {:mods [:ctrl] :key "[" :action :cancel}
                    {:mods [:ctrl] :key :g :action :back}])

(fn event->chord [event]
  (let [flags (: event :getFlags)]
    {:key (. hs.keycodes.map (: event :getKeyCode))
     :mods (filter #(. flags $1) modifiers)}))

(fn same-mods? [a b]
  (and (= (length a) (length b)) (every? #(includes? b $1) a)))

(fn bound? [items chord]
  (find-first #(and (or $1.action $1.items)
                    (= (string.lower (tostring $1.key)) chord.key)
                    (same-mods? (or $1.mods []) chord.mods))
              (concat items cancel-keys)))

(fn format-chord [{: key : mods}]
  (which-key.emacs-key mods key))

(fn guard-undefined-keys [path items]
  "Returns :enter and :exit lifecycle hooks guarding a menu's key sequence."
  (let [tap (atom nil)]
    {:enter (fn []
              (reset! tap
                      (hs.eventtap.new [hs.eventtap.event.types.keyDown]
                                       (fn [event]
                                         (let [chord (event->chord event)]
                                           (if (bound? items chord)
                                               false
                                               (do
                                                 (hs.timer.doAfter 0
                                                                   modal.deactivate-modal)
                                                 (if (includes? chord.mods :cmd)
                                                     false
                                                     (do
                                                       (notify (.. path " "
                                                                   (format-chord chord)
                                                                   " is undefined"))
                                                       true))))))))
              (: (deref tap) :start))
     :exit (fn []
             (when-let [t (deref tap)] (: t :stop) (reset! tap nil)))}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Keymap -> modal menu
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn pad [str width]
  (.. str (string.rep " " (- width (length str)))))

(fn node->item [node width]
  "Title shown in the leader alert, derived from the trie and the registry."
  (if node.items
      (.. "+" node.title)
      (let [command (get (deref commands) node.command)]
        (.. (pad node.title width) "  "
            (if command command.title "(undefined command)")))))

(fn keymap->menu [mode app node path trail]
  "
  Convert keymap NODE into a lib.modal menu. Leaves run their command against
  APP, the application resolved when the local leader was entered.
  "
  (let [width (reduce #(math.max $1 (length $2.title)) 0 node.items)
        items (map (fn [child]
                     (if child.items
                         (keymap->menu mode app child (.. path " " child.key)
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

(fn local-leader [?quiet]
  "
  Menu resolver for the local leader, `Cmd-Shift-,`. Returns the frontmost application's mode
  keymap as a modal menu, or nil (after notifying, unless ?QUIET) when it has
  no mode.
  "
  (let [app (hs.application.frontmostApplication)
        mode (mode-for-app app)
        minors (and mode (active-minor-modes app mode true))]
    (if mode
        (keymap->menu mode app {:title mode.id :items (keymap-of mode minors)}
                      leader-path
                      [(str.join " " (concat [mode.id] (map #$1.title minors)))])
        (when (not ?quiet)
          (notify (if app
                      (.. "No mode for " (: app :name) " ("
                          (tostring (: app :bundleID)) ")")
                      "No frontmost application"))
          nil))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Introspection
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn walk-keymap [nodes keys f]
  "Call (f keys node) for every node of a keymap trie, depth-first."
  (doseq [node nodes]
         (let [keys (conj keys (which-key.emacs-key node.mods node.key))]
           (f keys node)
           (when node.items
             (walk-keymap node.items keys f)))))

(fn describe-mode [?id]
  "
  Return a description of mode ?ID (default: the frontmost app's mode), like
  Emacs' describe-mode: the modes it derives from, its minor modes and the
  global ones and whether they are on, and every key sequence, prefix name and command, with the mode
  each inherited or minor-mode key comes from.
  "
  (let [app (hs.application.frontmostApplication)
        mode (if ?id (mode-by-id ?id) (mode-for-app app))]
    (if (not mode)
        "No mode"
        (let [own-app? (and app (= mode (mode-for-app app)))
              minors (minor-modes-of mode)
              active (if own-app? (active-minor-modes app mode) [])
              rows []]
          (walk-keymap (keymap-of mode active) []
                       (fn [keys node]
                         (conj! rows
                                [(str.join " " (concat [leader-path] keys))
                                 (if node.items (.. "+" node.title)
                                     node.command)
                                 (.. (if node.items
                                         ""
                                         (or (?. (deref commands) node.command
                                                 :title)
                                             "(undefined command)"))
                                     (if (= node.from mode.id) ""
                                         (.. "  (" node.from ")")))])))
          (let [width (fn [i]
                        (reduce #(math.max $1 (length (. $2 i))) 0 rows))
                keys-width (width 1)
                command-width (width 2)
                ancestors (map #$1.id (butlast (lineage mode)))]
            (str.join "\n" (concat [(.. mode.id " ("
                                        (str.join ", " (or mode.bundle-ids []))
                                        ")")]
                                   (if (seq ancestors)
                                       [(.. "Derived from "
                                            (str.join " ← "
                                                      (reverse ancestors)))]
                                       [])
                                   (if (seq minors)
                                       [(.. "Minor modes: "
                                            (str.join ", "
                                                      (map #(.. $1.title
                                                                (if (includes? active
                                                                               $1)
                                                                    " (on)"
                                                                    (if own-app?
                                                                        " (off)"
                                                                        "")))
                                                           minors)))]
                                       [])
                                   (let [globals (deref global-minor-modes)
                                         on (active-global-minor-modes)]
                                     (if (seq globals)
                                         [(.. "Global minor modes: "
                                              (str.join ", "
                                                        (map #(.. $1.title
                                                                  (if (includes? on
                                                                                 $1)
                                                                      " (on)"
                                                                      " (off)"))
                                                             globals)))]
                                         []))
                                   [""]
                                   (map (fn [[keys command title]]
                                          (.. "  " (pad keys keys-width) "  "
                                              (pad command command-width) "  "
                                              title))
                                        rows))))))))

(fn describe-key [mode-id keys]
  "Return the keymap node bound to KEYS, e.g. [:t :s], in mode MODE-ID."
  (loop [nodes (-?> (mode-by-id mode-id) (keymap-of)) node nil keys keys]
        (if (and nodes (seq keys))
            (let [found (find-first #(= $1.key (first keys)) nodes)]
              (recur (and found found.items) found (rest keys)))
            node)))

(fn list-commands []
  "Return all registered commands sorted by id."
  (sort-by #(. $1 :id) (vals (deref commands))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialization
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Minor-mode hooks
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; :active holds the hooked minor modes that are on, keyed by "mode-id/title";
;; :observers the AX observers watching hooked apps' titles, keyed by pid.
(local hooks (atom {:active {} :observers {} :watcher nil :timer nil}))

;; A window resizing tells, e.g., of a slideshow going full screen.
(local title-notifications [:AXTitleChanged
                            :AXFocusedWindowChanged
                            :AXMainWindowChanged
                            :AXWindowResized])

(fn hooked-minor? [minor]
  (or (hooked? (hook-name minor :-hook)) (hooked? (hook-name minor :-on-hook))
      (hooked? (hook-name minor :-off-hook))))

(fn hooked-minor-modes [mode]
  (filter hooked-minor? (minor-modes-of mode)))

(fn hooked-modes []
  (filter #(and (seq (or $1.bundle-ids [])) (seq (hooked-minor-modes $1)))
          (deref modes)))

(fn hooked-global-minor-modes []
  (filter hooked-minor? (deref global-minor-modes)))

(fn run-hook [minor on? app]
  "Run MINOR's -on-hook or -off-hook, as ON?, then its -mode-hook, with APP,
  and ON? too for the -mode-hook."
  (run-hooks (hook-name minor (if on? :-on-hook :-off-hook)) app)
  (run-hooks (hook-name minor :-hook) app on?))

(fn minor-states []
  "Each hooked minor mode of a running app, and each hooked global minor
  mode, with whether it is on."
  (concat (mapcat (fn [mode]
                    (let [app (running-app mode)]
                      (map (fn [minor]
                             {:key (.. mode.id "/" minor.title)
                              : minor
                              : app
                              :on? (and app
                                        (let [(ok? on?) (pcall minor.on? app)]
                                          (and ok? on?)))})
                           (hooked-minor-modes mode))))
                  (hooked-modes))
          (map (fn [minor]
                 {:key (.. :global/ minor.title)
                  : minor
                  :on? (let [(ok? on?) (pcall minor.on?)]
                         (and ok? on?))})
               (hooked-global-minor-modes))))

(fn schedule-hooks []
  "Check the minor modes with hooks again shortly, running the hooks of those
  that turned on or off."
  (when-let [timer (. (deref hooks) :timer)] (: timer :start))
  nil)

(fn observe-apps [apps]
  "Watch the window titles of APPS, and stop watching apps no longer in it."
  (let [pids (reduce #(assoc $1 (: $2 :pid) $2) {} apps)
        observers (. (deref hooks) :observers)]
    (each [pid observer (pairs observers)]
      (when (not (. pids pid)) (: observer :stop)))
    (swap! hooks assoc :observers
           (reduce-kv (fn [acc pid app]
                        (assoc acc pid
                               (or (. observers pid)
                                   (let [observer (hs.axuielement.observer.new pid)
                                         element (hs.axuielement.applicationElement app)]
                                     (: observer :callback schedule-hooks)
                                     (doseq [n title-notifications]
                                            (pcall #(: observer :addWatcher
                                                       element n)))
                                     (: observer :start)))))
                      {} pids))))

(fn hook-transitions [active states]
  "The hooks to run as [on? minor app] when minor modes go from ACTIVE, a map
  of keys to the minor modes that were on, to STATES, from `minor-states`. A
  minor mode that was on but has no state, its mode being gone, turns off."
  (concat (keep (fn [{: key : minor : app : on?}]
                  (if (and on? (not (. active key))) [true minor app]
                      (and (not on?) (. active key)) [false minor app]))
                states)
          (keep (fn [[key minor]]
                  (when (not (some #(= $1.key key) states))
                    [false minor nil])) active)))

(fn update-hooks []
  "Run the hooks of minor modes that turned on or off."
  (let [states (minor-states)]
    (observe-apps (keep running-app (hooked-modes)))
    (doseq [[on? minor app]
            (hook-transitions (. (deref hooks) :active) states)]
           (run-hook minor on? app))
    (swap! hooks assoc :active
           (reduce #(if $2.on? (assoc $1 $2.key $2.minor) $1) {} states))
    nil))

(fn stop-hooks []
  (let [{: watcher : timer : observers} (deref hooks)]
    (when watcher (: watcher :stop))
    (when timer (: timer :stop))
    (each [_ observer (pairs observers)] (: observer :stop))
    (swap! hooks assoc :watcher nil :timer nil :observers {})
    nil))

(fn start-hooks []
  "Watch apps launching, quitting and switching, checking the hooked minor
  modes, which are those whose hooks have functions at the time, then."
  (stop-hooks)
  (swap! hooks assoc :timer (hs.timer.delayed.new 0.5 update-hooks) :watcher
         (doto (hs.application.watcher.new (fn [_ event _]
                                             (when (includes? [hs.application.watcher.launched
                                                               hs.application.watcher.terminated
                                                               hs.application.watcher.activated]
                                                              event)
                                               (schedule-hooks))))
           (: :start)))
  (schedule-hooks))

(fn init [config]
  "Register the modes listed under :modes in config.fnl and start watching
  the minor modes whose hooks have functions; return the cleanup. Minor modes' :when
  bodies use config.fnl's :rules."
  (reset! rules (or config.rules []))
  (doseq [mode (or config.modes [])] (register-mode mode))
  (reset! global-minor-modes
          (map #(with-when (deref rules) $1 true)
               (or config.global-minor-modes [])))
  (doseq [minor (deref global-minor-modes)] (define-minor-hooks minor true))
  (start-hooks)
  stop-hooks)

{: init
 : register-mode
 : execute-command
 : local-leader
 : menu-item
 : menu-item-matching
 : notify
 : press-button
 : key-stroke
 : mode-for-app
 : lineage
 : merge-keymaps
 : keymap-of
 : minor-modes-of
 : with-when
 : active-minor-modes
 : active-global-minor-modes
 : hook-transitions
 : hook-name
 :recheck-hooks schedule-hooks
 : describe-mode
 : describe-key
 : list-commands
 :all-modes (fn [] (deref modes))
 :global-minor-modes (fn [] (deref global-minor-modes))}
