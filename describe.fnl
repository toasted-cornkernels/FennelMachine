"
Emacs-style help commands, under `Cmd-SPC h`:

  k  describe-key        read a chord (or a whole leader sequence) and say what
                         it runs: a Hammerspoon binding, a menu item of the
                         frontmost app or a macOS keyboard shortcut
  b  describe-bindings   every key Hammerspoon, the frontmost app's menus and
                         macOS bind right now
  w  where-is            pick a command and show the keys that run it
  .  describe-element    the accessibility element that has keyboard focus
  p  describe-element-at-pointer   the one under the mouse pointer
  m  describe-mode       the frontmost app's mode keymap
  f  describe-function   a command, config function or Hammerspoon API item:
                         its documentation, source and keys
  v  describe-variable   a hook, with its functions, or a value a module
                         exports, such as config.fnl's options
  a  apropos-command     commands whose name or documentation has some words
  e  view-echo-area-messages   past echo area messages and errors (*Messages*)
  =  describe-char       the character after the insertion point, or each one
                         of the selection: codepoint, Unicode name, UTF-8
  A  describe-app        the frontmost app: bundle, process, windows, mode
  W  describe-window     the focused window: frame, screen, Space, state

Short answers go to the echo area, long ones to the help viewer (lib/help.fnl).
"

(require-macros :lib.clojure)
(local hotkeys (require :lib.hotkeys))
(local help (require :lib.help))
(local minibuffer (require :lib.minibuffer))
(local apps (require :lib.apps))
(local modes (require :lib.modes))
(local {: palette} (require :lib.theme))
(local {: map
        : filter
        : remove
        : keep
        : mapcat
        : map-indexed
        : reduce
        : concat
        : conj
        : assoc
        : vec
        : take
        : drop
        : take-last
        : nth
        : find-first
        : includes?
        : sort
        : sort-by
        : group-by
        : index-by
        : distinct
        : seq
        : empty?
        : every?
        : atom
        : deref
        : reset!} (require :lib.core))

(local str (require :lib.string))

(local leader-action "lib.modal:activate-modal")
(local local-leader-action "lib.modal:activate-local-leader")
(local read-seconds 10)
(local home (os.getenv :HOME))

(local layer-names {:global "Global Hammerspoon key"
                    :leader "Leader menu"
                    :hotkey "Hammerspoon hotkey"
                    :system "macOS Keyboard Shortcuts"})

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn some-kv [f t]
  "The first truthy (F k v) over table T in `pairs` order, which, unlike the
  sequence functions, sees every key of a table that is partly a vector."
  (accumulate [found nil k v (pairs t) &until found]
    (f k v)))

(fn width [s] (or (utf8.len s) (length s)))

(fn pad [s w]
  (.. s (string.rep " " (math.max 0 (- w (width s))))))

(fn short-path [file]
  (if (str.starts-with? file home)
      (.. "~" (file:sub (+ (length home) 1)))
      file))

(fn location-string [loc]
  (when loc (.. (short-path loc.file) ":" loc.line)))

(fn first-line [s] (when s (s:match "^[^\n]*")))

(fn indented-lines [s]
  "The lines of S, indented by two spaces."
  (map #(.. "  " $1) (str.split s "\n")))

(fn clean-title [title]
  (str.trim (str.replace (tostring (or title "")) "^%+" "" {:pattern true})))

(fn front-name []
  (or (-?> (hs.application.frontmostApplication) (: :name)) "the frontmost app"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Bindings
;;
;; Every binding is an entry {:keys :layer :title :name :fn :doc :source}.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn resolve-action [action]
  "The function ACTION (a function or a \"module:function\" string) runs."
  (if (= (type action) :function) action (= (type action) :string)
      (let [(module-name fn-name) (action:match "^(.-):(.+)$")]
        (when module-name
          (let [(ok module) (pcall require module-name)]
            (when (and ok (= (type module) :table))
              (. module fn-name)))))))

(fn function-name [f]
  "A name for F found by looking it up in the loaded modules, e.g.
  hs.toggleConsole or launcher:show."
  (when (= (type f) :function)
    (or (some-kv (fn [k v] (when (= v f) (.. :hs. k))) hs)
        (some-kv (fn [module-name module]
                   ;; Skip internal modules such as hs.libcaffeinate in favour of the public
                   ;; one (hs.caffeinate) that exports the same function.
                   (when (and (= (type module) :table)
                              (not (module-name:match "^hs%.lib"))
                              (not (module-name:match "%._")))
                     (let [(ok found) (pcall some-kv
                                             (fn [k v]
                                               (when (and (= v f)
                                                          (= (type k) :string))
                                                 (if (= module-name :_G) k
                                                     (module-name:match :^hs)
                                                     (.. module-name "." k)
                                                     (.. module-name ":" k))))
                                             module)]
                       (when ok found)))) package.loaded))))

(fn fn-entry [keys layer title name f ?source]
  (let [source (or (hotkeys.fn-location f) ?source)]
    {: keys
     : layer
     : title
     :fn f
     :name (or name (function-name f) (location-string source)
               "anonymous function")
     :doc (hotkeys.docstring f)
     : source}))

(fn action-entry [keys layer title action]
  (fn-entry keys layer title (when (= (type action) :string) action)
            (resolve-action action)))

(fn chord-of [item]
  (let [mods (or item.mods [])]
    (if (includes? mods :hyper)
        (.. (hotkeys.chord [] (or (?. (get-config) :hyper :key) :F18)) " "
            (hotkeys.chord (remove #(= $1 :hyper) mods) item.key))
        (hotkeys.chord mods item.key))))

(fn leader-chord [?action]
  (let [action (or ?action leader-action)]
    (-?>> (or (. (get-config) :keys) [])
          (find-first #(= $1.action action))
          (chord-of))))

(fn global-entries []
  (map (fn [item]
         (action-entry (chord-of item) :global
                       (or item.title
                           (when (= item.action leader-action) "Leader menu"))
                       item.action)) (or (. (get-config) :keys) [])))

(fn app-entries []
  (let [app (apps.get-app)]
    (map (fn [item]
           (assoc (action-entry (chord-of item) :app item.title item.action)
                  :app app.key)) (or (and app app.keys) []))))

(fn leader-root []
  (let [app (apps.get-app)]
    (if (and app (seq app.items)) app (get-config))))

(fn bound? [item]
  (and item.key (not= item.key "") (or item.action item.items item.menu-fn)))

(fn submenu-of [item]
  "The menu ITEM opens: its :items, or what its :menu-fn builds (quietly)."
  (if item.items item
      item.menu-fn (let [(ok built) (pcall item.menu-fn true)]
                     (when ok built))))

(fn mode-command [id]
  (find-first #(= $1.id id) (modes.list-commands)))

(fn leaf-entry [keys path item]
  (if item.command
      (let [command (mode-command item.command)]
        (fn-entry keys :leader
                  (str.join " › "
                            (conj path (or (?. command :title) item.command)))
                  item.command (?. command :fn)))
      (let [title (clean-title item.title)
            title (if (and (= title "") (= (type item.action) :string))
                      (or (item.action:match ":(.+)$") item.action)
                      title)]
        (action-entry keys :leader (str.join " › " (conj path title))
                      item.action))))

(fn walk-menu [menu prefix path]
  "The entries of MENU's commands, its submenus' included, under the keys PREFIX
  and the titles PATH."
  (mapcat (fn [item]
            (let [keys (.. prefix " " (chord-of item))]
              (if (or item.items item.menu-fn)
                  (when-let [sub (submenu-of item)]
                            (walk-menu sub keys
                                       (conj path (clean-title item.title))))
                  [(leaf-entry keys path item)])))
          (filter #(and (bound? $1) (not= $1.action :previous))
                  (or menu.items []))))

(fn leader-entries []
  (concat (when-let [chord (leader-chord)] (walk-menu (leader-root) chord []))
          ;; The local leader opens the frontmost app's mode keymap.
          (let [local-chord (leader-chord local-leader-action)
                menu (and local-chord (modes.local-leader true))]
            (when menu
              (walk-menu menu local-chord [:Mode])))))

(fn leader-commands []
  "The leader menu's commands named module:fn, once each, with their keys and
  titles, for the launcher (M-x)."
  (let [chord (leader-chord)]
    (->> (if chord (walk-menu (get-config) chord []) [])
         (filter #(and $1.fn (= (type $1.name) :string)
                       ($1.name:match "^[%w_.-]+:[%w_!?<>*+=-]+$")))
         (group-by #(. $1 :name))
         (map (fn [[name es]]
                (let [e (. es 1)]
                  {: name
                   :title e.title
                   :fn e.fn
                   :doc e.doc
                   :keys (map #(. $1 :keys) es)})))
         (sort-by #(. $1 :name)))))

(fn hotkey-entry [record]
  (fn-entry record.chord :hotkey record.message nil record.fn
            (or record.location record.caller)))

(fn other-hotkey-entries [known]
  "Enabled hotkeys not described by config.fnl, e.g. those bound in code."
  (->> (hotkeys.active)
       (remove #(. known $1.chord))
       (map hotkey-entry)))

;; Menu key equivalents arrive as a character, a Carbon menu glyph code or a
;; private-use function-key character.
(local glyph-keys {2 :tab
                   4 :padenter
                   9 :space
                   10 :forwarddelete
                   11 :return
                   23 :delete
                   27 :escape
                   98 :pageup
                   100 :left
                   101 :right
                   102 :home
                   104 :up
                   105 :end
                   106 :down
                   107 :pagedown})

(local function-chars {63232 :up
                       63233 :down
                       63234 :left
                       63235 :right
                       63272 :forwarddelete
                       63273 :home
                       63275 :end
                       63276 :pageup
                       63277 :pagedown})

(local control-chars {"\t" :tab
                      "\r" :return
                      "\003" :padenter
                      " " :space
                      "\127" :delete
                      "\b" :delete
                      "\027" :escape})

(local shifted-chars {:! :1
                      "@" :2
                      "#" :3
                      :$ :4
                      "%" :5
                      :^ :6
                      :& :7
                      :* :8
                      "(" :9
                      ")" :0
                      :_ "-"
                      :+ "="
                      "{" "["
                      "}" "]"
                      :| "\\"
                      ":" ";"
                      "\"" "'"
                      :< ","
                      :> "."
                      :? "/"
                      "~" "`"})

(fn glyph-key [glyph]
  (when (= (type glyph) :number)
    (or (. glyph-keys glyph)
        (if (<= 111 glyph 122) (.. :f (- glyph 110))
            (<= 135 glyph 137) (.. :f (- glyph 122))
            (<= 159 glyph 162) (.. :f (- glyph 143))))))

(fn menu-chord [item]
  "The key equivalent of menu ITEM (from getMenuItems) in Emacs notation."
  (let [char item.AXMenuItemCmdChar
        code (when (and (= (type char) :string) (not= char ""))
               (let [(ok cp) (pcall utf8.codepoint char 1)] (when ok cp)))
        named (or (glyph-key item.AXMenuItemCmdGlyph)
                  (when code
                    (or (. function-chars code)
                        (when (<= 63236 code 63259) (.. :f (- code 63235)))
                        (. control-chars char))))
        ;; A shifted character is its base key with shift.
        base (when (and code (not named)) (. shifted-chars char))
        key (or named base (when code (char:lower)))
        mods (cond-> (vec item.AXMenuItemCmdModifiers) base (conj :shift))]
    (when key (hotkeys.chord mods key))))

(fn menu-items->entries [app-name items]
  (fn walk [items path]
    (mapcat (fn [item]
              (let [title item.AXTitle
                    label (if (and (= (type title) :string) (not= title ""))
                              (if path (.. path " › " title) title)
                              path)
                    submenu (?. item :AXChildren 1)]
                (if submenu
                    (walk submenu label)
                    (when-let [keys (and label (menu-chord item))]
                              [{: keys
                                :layer :menu
                                :app app-name
                                :title (if item.AXEnabled label
                                           (.. label " (disabled)"))
                                :name label
                                :enabled item.AXEnabled}]))))
            (or items [])))

  (walk items nil))

(fn with-menu-entries [k]
  "Call K with the frontmost app's menu items that have a key equivalent.
  Reading big menus takes a second or two, so it happens on a timer to let the
  echo area show what is going on first. (getMenuItems' callback form does the
  same work on the main thread and does not always call back.)"
  (if-let [app (hs.application.frontmostApplication)]
          (hs.timer.doAfter 0.05
                            #(let [(ok entries) (pcall #(menu-items->entries (: app
                                                                                :name)
                                                                             (: app
                                                                                :getMenuItems)))]
                               (when (not ok)
                                 (print (.. "describe: reading menus failed: "
                                            (tostring entries))))
                               (k (if ok entries [])))) (k [])))

(fn system-entries []
  (let [system-shortcuts (require :system-shortcuts)]
    (->> (system-shortcuts.shortcuts)
         (filter #(and $1.binding $1.enabled))
         (map (fn [s]
                (let [title (if s.category (.. s.category " › " s.name)
                                s.name)]
                  {:keys s.binding :layer :system : title :name title}))))))

(fn hammerspoon-entries []
  "Global keys, the frontmost app's keys, other hotkeys and the leader tree."
  (let [globals (global-entries)
        app-keys (app-entries)
        known (into {} (map #[$1.keys true] (concat globals app-keys)))]
    {: globals
     : app-keys
     :hotkeys (other-hotkey-entries known)
     :leader (leader-entries)}))

(fn layer-name [entry]
  (case entry.layer
    :app (.. entry.app " keys (Hammerspoon, while " entry.app " is frontmost)")
    :menu (.. entry.app "'s menu bar")
    layer (or (. layer-names layer) layer)))

(fn summary [entry]
  "A one-line description such as `s-SPC SPC runs launcher:show (Run)`."
  (.. entry.keys " runs " (case entry.layer
                            :menu (.. "the menu item " entry.title " in "
                                      entry.app)
                            :system (.. "the macOS shortcut " entry.title)
                            _ (.. entry.name
                                  (if (and entry.title
                                           (not= entry.title entry.name))
                                      (.. " (" entry.title ")")
                                      "")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-key
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local reader (atom nil))

(fn stop-reading []
  (when-let [{: tap : timer} (deref reader)] (: tap :stop) (: timer :stop)
            (reset! reader nil)))

(fn read-chord [prompt k]
  "Echo PROMPT and call K with the next chord typed. The chord never reaches
  Hammerspoon's hotkeys, the app or macOS. C-g or a timeout quits."
  (stop-reading)
  (minibuffer.message prompt read-seconds)
  (let [tap (hs.eventtap.new [hs.eventtap.event.types.keyDown]
                             (fn [event]
                               (let [chord (hotkeys.event-chord event)]
                                 (stop-reading)
                                 (hs.timer.doAfter 0
                                                   #(if (= chord :C-g)
                                                        (minibuffer.message :Quit)
                                                        (k chord)))
                                 true)))]
    (reset! reader
            {: tap
             :timer (hs.timer.doAfter read-seconds
                                      #(do
                                         (stop-reading)
                                         (minibuffer.message :Quit)))})
    (: tap :start)))

(fn field [label value]
  [[(pad (.. "  " label) 14) :dim] [(tostring value) :fg]])

(fn show-entry [entry ?shadowed]
  "Describe ENTRY in the help viewer, or in the echo area if a line will do."
  (let [shadowed? (and ?shadowed (> (length ?shadowed) 0))]
    (if (or entry.doc entry.source shadowed?)
        (let [lines (concat [[[entry.keys :key]
                              [" runs " :fg]
                              [entry.name :heading]]
                             ""
                             (field :Layer (layer-name entry))]
                            (when (and entry.title
                                       (not= entry.title entry.name))
                              [(field :Title entry.title)])
                            (when entry.source
                              [(field :Source (location-string entry.source))])
                            (when entry.doc
                              (into [""] (indented-lines entry.doc)))
                            (when shadowed?
                              (into [""
                                     [["Also bound to (shadowed by the above)"
                                       :heading]]]
                                    (map (fn [e]
                                           [[(.. "  " (layer-name e) ": ")
                                             :dim]
                                            [e.title :fg]])
                                         ?shadowed))))]
          (minibuffer.clear)
          (help.show {:title (.. "describe-key: " entry.keys)
                      : lines
                      :source entry.source}))
        (minibuffer.message (summary entry)))))

(fn find-keys [entries chord]
  "The entry bound to CHORD, preferring enabled ones."
  (or (find-first #(and (= $1.keys chord) (not= $1.enabled false)) entries)
      (find-first #(= $1.keys chord) entries)))

(fn describe-leader [menu keys path]
  (read-chord (.. "Describe key: " keys " -")
              (fn [chord]
                (let [item (find-first #(and (bound? $1)
                                             (= (chord-of $1) chord))
                                       (or menu.items []))
                      keys (.. keys " " chord)]
                  (if (not item)
                      (minibuffer.message (.. keys " is undefined"))
                      (= item.action :previous)
                      (minibuffer.message (.. keys
                                              " goes back to the previous menu"))
                      (or item.items item.menu-fn)
                      (if-let [sub (submenu-of item)]
                              (describe-leader sub keys
                                               (conj path
                                                     (clean-title item.title)))
                              (minibuffer.message (.. keys " ("
                                                      (clean-title item.title)
                                                      ") has no keymap in "
                                                      (front-name))))
                      (show-entry (leaf-entry keys path item)))))))

(fn describe-chord [chord]
  "Describe CHORD: Hammerspoon first, then macOS shortcuts, then the frontmost
  app's menus, which is the order they get to handle a key in."
  (if (and (hotkeys.lookup chord) (= chord (leader-chord)))
      (describe-leader (leader-root) chord [])
      (and (hotkeys.lookup chord) (= chord (leader-chord local-leader-action)))
      (if-let [menu (modes.local-leader true)]
              (describe-leader menu chord [:Mode])
              (minibuffer.message (.. chord " opens the local leader; "
                                      (front-name) " has no mode")))
      (do
        (minibuffer.message (.. "Looking up " chord "…") read-seconds)
        (with-menu-entries (fn [menus]
                             (let [record (hotkeys.lookup chord)
                                   hammerspoon (when record
                                                 (or (find-keys (concat (app-entries)
                                                                        (global-entries))
                                                                chord)
                                                     (hotkey-entry record)))
                                   layers [hammerspoon
                                           (find-keys (system-entries) chord)
                                           (find-keys menus chord)]
                                   ;; The layers that bind CHORD; LAYERS has holes where one doesn't.
                                   [primary & shadowed] (keep #(. layers $1)
                                                              [1 2 3])]
                               (if primary
                                   (show-entry primary shadowed)
                                   (minibuffer.message (.. chord
                                                           " is not bound by Hammerspoon, macOS shortcuts or "
                                                           (front-name)
                                                           "'s menus")))))))))

(fn describe-key []
  "Read a key (or a leader key sequence) and describe what it runs."
  (help.close)
  (read-chord "Describe key (C-g to quit): " describe-chord))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-bindings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn section [lines title entries]
  "LINES with a section TITLE listing ENTRIES, if there are any."
  (if (empty? entries)
      lines
      (let [key-width (math.min 26
                                (reduce #(math.max $1 (width $2.keys)) 0
                                        entries))]
        (concat lines (when (seq lines) [""]) [[[title :heading]]]
                (map (fn [e]
                       (let [desc (or e.title e.name)
                             extra (if (and e.title e.name
                                            (not= e.title e.name))
                                       e.name
                                       nil)]
                         [[(.. "  " (pad e.keys key-width) "  ") :key]
                          [desc :fg]
                          [(if extra (.. "  " extra) "") :dim]]))
                     entries)))))

(fn describe-bindings []
  "Show every key binding in effect: Hammerspoon's, the frontmost app's menu
  shortcuts and macOS keyboard shortcuts."
  (let [{: globals : app-keys :hotkeys others : leader} (hammerspoon-entries)
        app-name (front-name)
        lines (-> []
                  (section "Global keys (Hammerspoon)" globals)
                  (section (.. app-name " keys (Hammerspoon)") app-keys)
                  (section "Other Hammerspoon hotkeys" others)
                  (section "Leader menu" leader)
                  (section "macOS Keyboard Shortcuts" (system-entries)))]
    (minibuffer.message (.. "Reading " app-name "'s menus…") read-seconds)
    (with-menu-entries (fn [menus]
                         (let [lines (section lines (.. app-name " menu bar")
                                              menus)]
                           (minibuffer.clear)
                           (help.show {:title (.. "describe-bindings: "
                                                  app-name)
                                       : lines}))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; where-is
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn other-mode-entries []
  "Local leader keys of the modes of apps that are not frontmost."
  (let [chord (leader-chord local-leader-action)
        front (hs.application.frontmostApplication)
        bundle-id (and front (: front :bundleID))]
    (fn walk [mode nodes prefix]
      (mapcat (fn [node]
                (let [keys (.. prefix " " (hotkeys.chord node.mods node.key))]
                  (if node.items
                      (walk mode node.items keys)
                      (let [command (mode-command node.command)]
                        [(assoc (fn-entry keys :leader (?. command :title)
                                          node.command (?. command :fn))
                                :context (.. "in " mode.title))]))))
              nodes))

    (->> (modes.all-modes)
         (remove #(includes? $1.bundle-ids bundle-id))
         (mapcat #(walk $1 (modes.keymap-of $1) chord)))))

(fn entry-id [e]
  "What tells ENTRY's command from others: menu items and macOS shortcuts
  have their own namespaces."
  (.. (if (= e.layer :menu) "menu:"
          (= e.layer :system) "macos:"
          "") e.name))

(fn where-is-candidates [menus]
  (let [{: globals : app-keys :hotkeys others : leader} (hammerspoon-entries)
        entries (concat globals app-keys others leader (other-mode-entries)
                        (system-entries) menus)
        groups (group-by entry-id entries)]
    (map (fn [id]
           (let [group (. groups id)
                 entry (. group 1)
                 keys (map #(if $1.context (.. $1.keys " (" $1.context ")")
                                $1.keys) group)]
             {:text entry.name
              :keywords (or entry.title "")
              :annotation (.. (if (and entry.title
                                       (not= entry.title entry.name))
                                  (.. entry.title "  ")
                                  "")
                              (case entry.layer
                                :menu "menu  "
                                :system "macOS  "
                                _ "")
                              (str.join ", " keys))
              : entry
              : keys})) (distinct (map entry-id entries)))))

(fn where-is []
  "Read a command in the minibuffer and show the keys that run it."
  (help.close)
  (minibuffer.completing-read "Where is command: " nil
                              {:on-accept (fn [candidate input]
                                            (if candidate
                                                (minibuffer.message (.. candidate.entry.name
                                                                        " is on "
                                                                        (str.join ", "
                                                                                  candidate.keys))
                                                                    6)
                                                (when (and input
                                                           (not= input ""))
                                                  (minibuffer.message (.. input
                                                                          " is not on any key")))))})
  (hs.timer.doAfter 0.01
                    #(when (minibuffer.active?)
                       (minibuffer.set-collection (where-is-candidates []))
                       (with-menu-entries (fn [menus]
                                            (when (minibuffer.active?)
                                              (minibuffer.set-collection (where-is-candidates menus))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-element
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn attr [element name]
  (let [(ok value) (pcall #(: element :attributeValue name))]
    (when ok value)))

(fn element-label [element]
  (let [role (or (attr element :AXRole) "?")
        title (or (attr element :AXTitle) (attr element :AXDescription))]
    (if (and (= (type title) :string) (not= title ""))
        (.. role " “" title "”")
        role)))

(fn one-line [s max]
  (let [s (str.replace (tostring s) "\n" "⏎")]
    (if (> (width s) max)
        (.. (s:sub 1 (or (utf8.offset s max) (length s))) "…")
        s)))

(fn format-value [value]
  (if (= (type value) :userdata)
      (if (= (getmetatable value) (hs.getObjectMetatable :hs.axuielement))
          (element-label value)
          (tostring value))
      (= (type value) :table)
      (if (and value.x value.y value.w value.h)
          (string.format "x=%d y=%d w=%d h=%d" value.x value.y value.w value.h)
          (and value.x value.y)
          (string.format "x=%d y=%d" value.x value.y)
          (and value.w value.h)
          (string.format "w=%d h=%d" value.w value.h)
          (= (length value) 0)
          (if (next value) (one-line (hs.inspect value
                                                 {:newline " " :indent ""})
                                     120) "[]")
          (.. "[" (length value) "] "
              (str.join ", " (map format-value (take 3 value)))
              (if (> (length value) 3) ", …" "")))
      (= (type value) :string)
      (one-line (.. "\"" value "\"") 160)
      (tostring value)))

(fn ancestor-labels [element]
  "The labels of ELEMENT's ancestors, up to 30 of them."
  (loop [parent (attr element :AXParent) depth 0 labels []]
        (if (and parent (< depth 30))
            (let [label (.. "  " (element-label parent))]
              (recur (attr parent :AXParent) (+ depth 1) (conj labels label)))
            labels)))

(fn element-lines [element]
  (let [ok-value (fn [ok value] (when ok value))
        attr-names (sort (or (ok-value (pcall #(: element :attributeNames))) []))
        actions (ok-value (pcall #(: element :actionNames)))
        params (ok-value (pcall #(: element :parameterizedAttributeNames)))
        name-width (reduce #(math.max $1 (width $2)) 0 attr-names)
        attribute-lines (map (fn [name]
                               (let [value (attr element name)]
                                 [[(.. "  " (pad name name-width) "  ") :key]
                                  [(if (= value nil) :nil
                                       (format-value value))
                                   (if (= value nil) :dim :fg)]]))
                             attr-names)
        action-lines (when (and actions (> (length actions) 0))
                       (into ["" [[:Actions :heading]]]
                             (map (fn [action]
                                    (let [(_ desc) (pcall #(: element
                                                              :actionDescription
                                                              action))]
                                      [[(.. "  " (pad action name-width) "  ")
                                        :key]
                                       [(or desc "") :fg]]))
                                  actions)))
        param-lines (when (and params (> (length params) 0))
                      [""
                       [["Parameterized attributes" :heading]]
                       (.. "  " (str.join ", " params))])
        ancestors (ancestor-labels element)
        app-lines (let [(ok pid) (pcall #(: element :pid))
                        app (and ok pid (hs.application.applicationForPID pid))]
                    (when app
                      [""
                       (field :App (.. (: app :name) " ("
                                       (tostring (: app :bundleID)) ", pid " pid
                                       ")"))]))]
    (concat [[[:Attributes :heading]]] attribute-lines action-lines param-lines
            ["" [[:Ancestors :heading]]] ancestors app-lines)))

(fn show-element [element what]
  (if element
      (help.show {:title (.. "describe-element: " (element-label element) " ("
                             what ")")
                  :lines (element-lines element)})
      (minibuffer.message (.. "No accessibility element " what))))

(fn focused-element []
  "The element with keyboard focus. The system-wide query sometimes comes back
  empty right after an app switch, so ask the frontmost app first."
  (let [front (hs.application.frontmostApplication)
        app (and front (hs.axuielement.applicationElement front))]
    (or (and app (attr app :AXFocusedUIElement))
        (attr (hs.axuielement.systemWideElement) :AXFocusedUIElement)
        (and app (attr app :AXFocusedWindow)))))

(fn describe-element []
  "Describe the accessibility element that has keyboard focus."
  (show-element (focused-element) :focused))

(fn describe-element-at-pointer []
  "Describe the accessibility element under the mouse pointer."
  (show-element (hs.axuielement.systemElementAtPosition (hs.mouse.absolutePosition))
                "at pointer"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn describe-mode []
  "Show the frontmost app's mode keymap."
  (let [description (modes.describe-mode)]
    (if (= description "No mode")
        (minibuffer.message (.. "No mode for " (front-name)))
        (help.show {:title (.. "describe-mode: " (front-name))
                    :lines [description]}))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-function and apropos-command
;;
;; Functions are {:name :kind :fn :doc :source :title :keys} where :kind is
;; :command (bound to a key), :launcher, :function (exported by one of the
;; config's modules) or :api (Hammerspoon's reference documentation).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn own-file? [file]
  (and file (str.starts-with? file (.. hs.configdir "/"))))

(fn module-functions []
  "Functions exported by the config's own modules, named like actions."
  (let [
        ;; Collected in place, so a module that fails halfway keeps what it read.
        acc []]
    (each [module-name module (pairs package.loaded)]
      (when (and (= (type module) :table) (= (type module-name) :string)
                 (not (module-name:match "^hs[%._]")))
        (pcall #(each [k v (pairs module)]
                  (when (and (= (type k) :string) (= (type v) :function))
                    (let [loc (hotkeys.fn-location v)]
                      (when (and loc (own-file? loc.file))
                        (table.insert acc
                                      {:name (.. module-name ":" k)
                                       :kind :function
                                       :fn v
                                       :source loc
                                       :doc (hotkeys.docstring v)}))))))))
    (sort-by #(. $1 :name) acc)))

(fn launcher-commands []
  (let [(ok items) (pcall #((. (require :launcher) :system-commands)))]
    (map (fn [c]
           {:name c.text
            :kind :launcher
            :fn c.run
            :keywords c.keywords
            :doc (hotkeys.docstring c.run)
            :source (hotkeys.fn-location c.run)}) (if ok items []))))

(fn commands []
  "Bound commands, launcher commands and the config's functions, merged by name
  and by function so each appears once with all its keys."
  (let [candidates (concat (->> (where-is-candidates [])
                                (remove #(= $1.entry.layer :system))
                                (map (fn [{: entry : keys}]
                                       {:name entry.name
                                        :kind :command
                                        :fn entry.fn
                                        :doc entry.doc
                                        :source entry.source
                                        :title (when (not= entry.title
                                                           entry.name)
                                                 entry.title)
                                        :keys (vec keys)})))
                           (launcher-commands) (module-functions))
        ;; Built in place: a command merged into KNOWN updates the one entry
        ;; that BY-NAME, BY-FN and ORDER all hold.
        by-name {}
        by-fn {}
        order []]
    (doseq [c candidates]
           (if-let [known (or (. by-name c.name) (and c.fn (. by-fn c.fn)))]
                   (do
                     (doseq [k
                             (or c.keys [])
                             :when
                             (not (includes? known.keys k))]
                            (table.insert known.keys k))
                     (doseq [prop
                             [:fn :doc :source :title :keywords]
                             :when
                             (= nil (. known prop))]
                            (tset known prop (. c prop))))
                   (let [c (assoc c :keys (or c.keys []))]
                     (tset by-name c.name c)
                     (when c.fn (tset by-fn c.fn c))
                     (table.insert order c))))
    order))

(local api-cache (atom nil))

(fn api-item [path node module?]
  "An :api function for the hs.doc NODE at PATH. Its text starts with a
  `Type: signature` line, except for modules."
  (let [text (tostring node)
        (api-type signature) (text:match "^(%a+): ([^\n]*)")
        api-type (if module? :Module (or api-type :Item))
        name (if (= api-type :Method) (path:gsub "%.([^%.]+)$" ":%1") path)
        body (if module? text (or (text:match "^[^\n]*\n%s*\n(.*)$") ""))]
    {: name
     :kind :api
     : api-type
     :module (or (path:match "^(.+)%.[^%.]+$") path)
     :signature (when (not module?) signature)
     :desc (first-line (body:match "^%s*(.-)%s*$"))
     :doc (body:match "^(.-)%s*$")}))

(fn hs-api []
  "Every module and item of the reference documentation bundled with
  Hammerspoon (hs.doc), built once: it takes about half a second."
  (when (not (deref api-cache))
    (let [tree (getmetatable hs.doc)
          ;; Collected in place, so a walk that fails halfway keeps what it read.
          items []]
      (fn walk [path node]
        (doseq [name
                (or (tree._children path) [])
                :let
                [full
                 (.. path "." name)
                 child
                 (. node name)
                 kids
                 (tree._children full)]
                :when
                child]
               (if (and kids (> (length kids) 0))
                   (do
                     (table.insert items (api-item full child true))
                     (walk full child))
                   (table.insert items (api-item full child false)))))

      (doseq [root [:hs :spoon]]
             (let [(ok node) (pcall #(. hs.doc root))]
               (when (and ok node) (pcall walk root node))))
      (reset! api-cache (sort-by #(. $1 :name) items))))
  (deref api-cache))

(fn api-function [item]
  "The Lua value ITEM documents, if it is a plain function reachable from _G."
  (when (not= item.api-type :Method)
    (let [value (reduce (fn [value part]
                          (if (= (type value) :table)
                              (let [(ok v) (pcall #(. value part))]
                                (when ok v))
                              value)) _G
                        (str.re-seq "[^%.]+" item.name))]
      (when (= (type value) :function) value))))

(fn kind-phrase [c]
  (case c.kind
    :command "a command"
    :launcher "a launcher command"
    :function (.. "a function in " (or (c.name:match "^(.-):") "the config"))
    :api (if (= c.api-type :Module) "a Hammerspoon module"
             (.. "a Hammerspoon " (c.api-type:lower) " in " c.module))
    _ "a function"))

(fn describe-function-lines [c ?bound]
  (let [keys (or (and (> (length (or c.keys [])) 0) c.keys)
                 (and ?bound ?bound.keys))
        doc (or c.doc (and ?bound ?bound.doc))]
    (concat [[[c.name :heading] [(.. " is " (kind-phrase c) ".") :fg]] ""]
            (when c.signature
              [[[(.. "  " c.signature) :key]] ""])
            (when c.title [(field :Title c.title)])
            [(field :Keys (if (and keys (> (length keys) 0))
                              (str.join ", " keys)
                              "not on any key"))]
            (when c.source
              [(field :Source (location-string c.source))]) [""]
            (if doc
                (indented-lines doc)
                [[["  Not documented." :dim]]]))))

(fn show-function [c all]
  (let [bound (when (= c.kind :api)
                (when-let [f (api-function c)] (find-first #(= $1.fn f) all)))
        ;; A command that is a named function, e.g. Lock Screen runs
        ;; hs.caffeinate.lockScreen: describe that too.
        runs (when (and c.fn (not= c.kind :api))
               (let [name (function-name c.fn)]
                 (when (and name (not= name c.name)) name)))
        api (when runs
              (find-first #(= $1.name runs) (hs-api)))
        lines (describe-function-lines (if api
                                           (setmetatable {:signature (or c.signature
                                                                         api.signature)
                                                          :doc (or c.doc
                                                                   api.doc)}
                                                         {:__index c})
                                           c)
                                       bound)]
    (help.show {:title (.. "describe-function: " c.name)
                :lines (if runs
                           (concat (take 2 lines) [(field :Runs runs)]
                                   (drop 2 lines))
                           lines)
                :source c.source})))

(fn function-annotation [c]
  (if (> (length (or c.keys [])) 0)
      (str.join ", " c.keys)
      (one-line (or (first-line c.doc) c.desc c.title
                    (case c.kind
                      :launcher "launcher command"
                      _ c.kind)) 70)))

(fn describe-function []
  "Read a command, function or Hammerspoon API name and describe it."
  (help.close)
  (let [all (commands)]
    (minibuffer.completing-read "Describe function: " nil
                                {:on-accept (fn [candidate input]
                                              (if candidate
                                                  (show-function candidate.command
                                                                 all)
                                                  (when (and input
                                                             (not= input ""))
                                                    (minibuffer.message (.. "No function named "
                                                                            input)))))})
    (hs.timer.doAfter 0.01
                      #(when (minibuffer.active?)
                         (let [own (map (fn [c]
                                          {:text c.name
                                           :keywords (.. (or c.title "") " "
                                                         (or c.keywords ""))
                                           :annotation (function-annotation c)
                                           :command c})
                                        all)
                               by-name (index-by #(. $1 :name) all)
                               api (hs-api)]
                           ;; A bound API function, e.g. hs.toggleConsole: one entry with both
                           ;; its keys and its reference documentation, so the command itself
                           ;; (which show-function gets) takes the API's signature and doc.
                           (doseq [c
                                   api
                                   :let
                                   [command (. by-name c.name)]
                                   :when
                                   command]
                                  (set command.signature c.signature)
                                  (when (not command.doc)
                                    (set command.doc c.doc)))
                           (minibuffer.set-collection (concat own
                                                              (keep (fn [c]
                                                                      (when (not (. by-name
                                                                                    c.name))
                                                                        {:text c.name
                                                                         :annotation (.. c.api-type
                                                                                         "  "
                                                                                         (one-line (or c.desc
                                                                                                       "")
                                                                                                   60))
                                                                         :command c}))
                                                                    api))))))))

(fn apropos-matches [words]
  (filter (fn [c]
            (let [haystack (str.lower-case (table.concat [c.name
                                                          (or c.title "")
                                                          (or c.doc "")
                                                          (or c.keywords "")]
                                                         " "))]
              (every? #(not= nil (haystack:find $1 1 true)) words)))
          (commands)))

(fn apropos [input]
  (let [words (str.re-seq "%S+" (input:lower))
        matches (sort-by #(. $1 :name) (apropos-matches words))]
    (if (empty? matches)
        (minibuffer.message (.. "No command matches “" input "”"))
        (help.show {:title (.. "apropos-command: " input " (" (length matches)
                               ")")
                    :lines (mapcat (fn [c]
                                     [[[c.name :heading]
                                       [(if (> (length c.keys) 0)
                                            (.. "  " (str.join ", " c.keys))
                                            "")
                                        :key]]
                                      [[(.. "  "
                                            (or (first-line c.doc) c.title
                                                (.. (kind-phrase c)
                                                    ", not documented")))
                                        (if (or c.doc c.title) :fg :dim)]]])
                                   matches)}))))

(fn apropos-command []
  "Read words and list the commands whose name, title or documentation
  contains all of them."
  (help.close)
  (minibuffer.completing-read "Apropos command (words): " []
                              {:on-accept (fn [_ input]
                                            (if (and input (input:find "%S"))
                                                (apropos input)
                                                (minibuffer.message :Quit)))}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-variable
;;
;; Variables are {:name :kind :value :doc} where :kind is :hook (lib/hooks.fnl)
;; or :variable, a value other than a function exported by one of the
;; config's modules, such as config.fnl's options (config:hyper).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn own-module? [module-name]
  (let [(ok path) (pcall fennel.searchModule module-name)]
    (and ok (own-file? path))))

(fn module-variables []
  "Values other than functions exported by the config's own modules."
  (mapcat (fn [[module-name module]]
            (when (and (= (type module-name) :string) (= (type module) :table)
                       (own-module? module-name))
              (let [(ok? vars) (pcall keep
                                      (fn [[k v]]
                                        (when (and (= (type k) :string)
                                                   (not= (type v) :function))
                                          {:name (.. module-name ":" k)
                                           :kind :variable
                                           :value v}))
                                      module)]
                (when ok? vars)))) package.loaded))

(fn hook-variables []
  (let [hooks (require :lib.hooks)]
    (map (fn [name]
           {: name
            :kind :hook
            :value (hooks.hook-functions name)
            :doc (hooks.hook-doc name)}) (hooks.hook-names))))

(fn variables []
  "The hooks and the config's modules' variables, sorted by name."
  (sort-by #(. $1 :name) (concat (hook-variables) (module-variables))))

(fn atom? [v]
  "Whether V is a lib.atom atom: {:state … :watchers {…}}."
  (and (= (type v) :table) (= (type (rawget v :watchers)) :table)
       (every? (fn [[k]] (or (= k :state) (= k :watchers))) v)))

(local max-value-lines 40)

(fn value-lines [value]
  "VALUE as indented lines, at most `max-value-lines` of them."
  (let [lines (str.split (fennel.view value {:depth 4}) "\n")]
    (concat (map #[[(.. "  " $1) :fg]] (take max-value-lines lines))
            (when (> (length lines) max-value-lines)
              [[[(.. "  … " (- (length lines) max-value-lines) " more lines")
                 :dim]]]))))

(fn hook-function-lines [fns]
  (if (empty? fns)
      [[["  No functions have been added to it." :dim]]]
      (map (fn [f]
             (let [name (function-name f)
                   loc (location-string (hotkeys.fn-location f))
                   doc (first-line (hotkeys.docstring f))]
               [[(.. "  " (or name loc "an anonymous function")) :key]
                [(if (and name loc) (.. "  " loc) "") :dim]
                [(if doc (.. "  " doc) "") :fg]])) fns)))

(fn describe-variable-lines [v]
  (concat [[[v.name :heading]
            [(if (= v.kind :hook)
                 " is a hook."
                 (.. " is a variable in "
                     (or (v.name:match "^(.-):") "the config") "."))
             :fg]]
           ""]
          (if (= v.kind :hook)
              (concat [[["Its functions, in the order they run:" :fg]]]
                      (hook-function-lines v.value))
              (atom? v.value)
              (concat [[["It's an atom holding:" :fg]]]
                      (value-lines (deref v.value)))
              (concat [[["Its value is:" :fg]]] (value-lines v.value)))
          [""] (if v.doc
                  (indented-lines v.doc)
                  [[["  Not documented." :dim]]])))

(fn variable-annotation [v]
  (if (= v.kind :hook)
      (let [n (length v.value)]
        (.. (if (= n 1) "1 function" (.. n " functions")) "  "
            (one-line (or (first-line v.doc) "") 60)))
      (atom? v.value)
      (.. "atom  "
          (one-line (fennel.view (deref v.value) {:one-line? true}) 60))
      (one-line (fennel.view v.value {:one-line? true :depth 2}) 70)))

(fn describe-variable []
  "Read a hook or a variable of the config's modules and describe it: its
  value, or for a hook its functions, and its documentation."
  (help.close)
  (minibuffer.completing-read "Describe variable: "
                              (map (fn [v]
                                     {:text v.name
                                      :annotation (variable-annotation v)
                                      :variable v})
                                   (variables))
                              {:on-accept (fn [candidate input]
                                            (if candidate
                                                (help.show {:title (.. "describe-variable: "
                                                                       candidate.variable.name)
                                                            :lines (describe-variable-lines candidate.variable)})
                                                (when (and input
                                                           (not= input ""))
                                                  (minibuffer.message (.. "No variable named "
                                                                          input)))))})
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; view-echo-area-messages
;;
;; minibuffer.message prints every message to the console, which therefore
;; already is *Messages*; this reads the messages (and errors) back from it.
;; Like the console, it starts over when the config reloads.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local max-messages 500)

(fn error-line? [text]
  (or (text:find :ERROR) (text:find "[Ee]rror:") (text:find "stack traceback")))

(fn console-message [time rest]
  "The echo area message or error that a console line logged at TIME with
  text REST starts, without its timestamp; nil for other lines."
  (if-let [message (rest:match "^message: (.*)$")] {: time :text message}
          (when (error-line? rest)
            {: time
             :text (-> rest
                       (: :gsub "^%s*%d+:%d+:%d+%s+" "")
                       (: :match "^%s*(.-)$"))
             :error? true})))

(fn messages []
  "{:time :text :error?} for the messages and errors in the console."
  (let [{: acc} (reduce (fn [{: acc : last &as state} line]
                          (let [(time rest) (line:match "^%d+%-%d+%-%d+ (%d+:%d+:%d+): (.*)$")]
                            (if time
                                (let [message (console-message time rest)]
                                  (when message (table.insert acc message))
                                  {: acc :last message})
                                ;; A line that continues the last message.
                                (do
                                  (when (and last (line:find "%S"))
                                    (table.insert acc
                                                  {:time ""
                                                   :text line
                                                   :error? last.error?}))
                                  state)))) {:acc []}
                        (str.split (or (hs.console.getConsole) "") "\n"))]
    (take-last max-messages acc)))

(fn view-echo-area-messages []
  "Show the echo area's past messages, and errors, like Emacs' *Messages*."
  (let [all (messages)]
    (if (empty? all)
        (minibuffer.message "No messages yet")
        (do
          (minibuffer.clear)
          (help.show {:title (.. "*Messages* (" (length all) ")")
                      :at-end true
                      :lines (map (fn [m]
                                    [[(pad m.time 8) :dim]
                                     ["  " :fg]
                                     [m.text (if m.error? palette.error :fg)]])
                                  all)})))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-char
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local max-chars 300)

(fn utf16-offset->index [s units]
  "The byte index in S of the character UNITS UTF-16 code units in."
  ;; utf8.codes fails at the first invalid byte, so this stops as soon as it
  ;; gets there rather than reading the whole string.
  (let [(ok _ index) (pcall #(accumulate [(seen index) (values 0 nil) i c (utf8.codes s)
                                          &until index]
                               (if (>= seen units)
                                   (values seen i)
                                   (values (+ seen (if (>= c 65536) 2 1)) nil))))]
    (when ok index)))

(fn text-at-point []
  "The focused element's selected text, or else the character after its
  insertion point, like Emacs' char-after. Also returns :selection or :point."
  (let [element (focused-element)
        selected (and element (attr element :AXSelectedText))]
    (if (and (= (type selected) :string) (not= selected ""))
        (values selected :selection)
        (let [range (and element (attr element :AXSelectedTextRange))
              value (and element (attr element :AXValue))
              location (and (= (type range) :table)
                            (or range.location range.loc))
              i (and location (= (type value) :string)
                     (utf16-offset->index value location))]
          (when i
            (values (value:sub i (- (or (utf8.offset value 2 i)
                                        (+ (length value) 1))
                                    1)) :point))))))

(fn unicode-names [codepoints]
  "Unicode names of CODEPOINTS, from ICU's Any-Name transform."
  (let [js (.. "ObjC.import('Foundation');"
               "ObjC.unwrap($.NSString.stringWithString(String.fromCodePoint("
               (str.join "," codepoints)
               ")).stringByApplyingTransformReverse('Any-Name', false))")
        (ok result) (hs.osascript.javascript js)
        names (if (and ok (= (type result) :string))
                  (str.re-seq "\\N{(.-)}" result)
                  [])]
    (if (= (length names) (length codepoints)) names [])))

(fn shown-char [cp]
  "How to show codepoint CP: control characters as ^X, combining marks on ◌."
  (if (< cp 32) (.. "^" (utf8.char (+ cp 64)))
      (= cp 127) "^?"
      (or (<= 768 cp 879) (<= 8400 cp 8447)) (.. "◌" (utf8.char cp))
      (utf8.char cp)))

(fn char-info [cp name]
  {:char (shown-char cp)
   :code (string.format "U+%04X" cp)
   :name (or name "?")
   :utf8 (str.join " "
                   (map #(string.format "%02X" $1)
                        [(string.byte (utf8.char cp) 1 -1)]))
   :decimal cp})

(fn describe-char []
  "Describe the character after the insertion point, or each character of the
  selection: its codepoint, Unicode name and UTF-8 bytes."
  (let [(text where) (text-at-point)]
    (if (not text)
        (minibuffer.message (.. "No text at point in " (front-name)))
        (let [codepoints (let [(ok cps) (pcall #(icollect [_ c (utf8.codes text)]
                                                  c))]
                           (if ok cps []))
              shown (take max-chars codepoints)
              names (unicode-names shown)
              infos (map-indexed (fn [i cp] (char-info cp (nth names i))) shown)]
          (if (empty? infos)
              (minibuffer.message "Not valid UTF-8")
              (and (= (length infos) 1) (= where :point))
              (let [c (. infos 1)]
                (minibuffer.message (.. "Char: " c.char "  " c.code "  " c.name
                                        "  (" c.decimal ", UTF-8 " c.utf8 ")")
                                    8))
              (help.show {:title (.. "describe-char: "
                                     (if (= where :selection) :selection
                                         :point))
                          :lines (concat [(.. (length codepoints)
                                              " characters, " (length text)
                                              " bytes in UTF-8"
                                              (if (> (length codepoints)
                                                     max-chars)
                                                  (.. "; the first " max-chars
                                                      " are shown")
                                                  ""))
                                          ""]
                                         (map (fn [c]
                                                [[(pad (.. "  " c.char) 6) :fg]
                                                 [(pad c.code 10) :key]
                                                 [(pad c.name 44) :fg]
                                                 [c.utf8 :dim]])
                                              infos))}))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; describe-app and describe-window
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn yes-no [x] (if x :yes :no))

(fn window-flags [win]
  (let [flags (keep (fn [[f label]]
                      (let [(ok v) (pcall #(: win f))]
                        (if (= f :isStandard)
                            (when (and ok (not v)) "not standard")
                            (when (and ok v) label))))
                    [[:isMinimized :minimized]
                     [:isFullScreen "full screen"]
                     [:isStandard nil]])]
    (if (seq flags) (.. "  (" (str.join ", " flags) ")") "")))

(fn describe-app []
  "Describe the frontmost app: its bundle, process, windows, mode and keys."
  (let [app (hs.application.frontmostApplication)]
    (if (not app)
        (minibuffer.message "No frontmost app")
        (let [name (: app :name)
              path (: app :path)
              bundle-id (: app :bundleID)
              info (or (and path (hs.application.infoForBundlePath path)) {})
              mode (find-first #(includes? $1.bundle-ids bundle-id)
                               (modes.all-modes))
              windows (or (: app :allWindows) [])
              focused (: app :focusedWindow)
              lines (concat [[[name :heading]
                              [(.. "  " (or info.CFBundleShortVersionString "")
                                   (if info.CFBundleVersion
                                       (.. " (" info.CFBundleVersion ")")
                                       ""))
                               :dim]]
                             ""
                             (field "Bundle ID" (tostring bundle-id))
                             (field :Path (if path (short-path path) "?"))
                             (field :PID (: app :pid))
                             (field :Kind
                                    (case (: app :kind)
                                      1 "regular (in the Dock)"
                                      0 "accessory (no Dock icon)"
                                      _ :background))
                             (field :Hidden (yes-no (: app :isHidden)))
                             (field :Mode
                                    (if mode
                                        (.. mode.title "  (" (leader-chord)
                                            " m)")
                                        :none))
                             (field "App keys"
                                    (.. (length (app-entries))
                                        " Hammerspoon keys"))
                             ""
                             [[(.. "Windows (" (length windows) ")") :heading]]]
                            (map (fn [win]
                                   [[(if (= win focused) "* " "  ") :key]
                                    [(let [t (: win :title)]
                                       (if (and t (not= t "")) t "(untitled)"))
                                     :fg]
                                    [(window-flags win) :dim]])
                                 windows))]
          (minibuffer.message (.. "Reading " name "'s menus…") read-seconds)
          (with-menu-entries (fn [menus]
                               (let [lines (concat lines
                                                   [""
                                                    (field "Menu keys"
                                                           (.. (length menus)
                                                               " ("
                                                               (leader-chord)
                                                               " h b lists them)"))])]
                                 (minibuffer.clear)
                                 (help.show {:title (.. "describe-app: " name)
                                             : lines}))))))))

(fn describe-window []
  "Describe the focused window: its frame, screen, Space and state."
  (let [win (hs.window.focusedWindow)]
    (if (not win)
        (minibuffer.message (.. "No focused window in " (front-name)))
        (let [app (: win :application)
              frame (: win :frame)
              screen (: win :screen)
              (spaces-ok spaces) (pcall #(hs.spaces.windowSpaces win))
              (screen-spaces-ok screen-spaces) (pcall #(hs.spaces.spacesForScreen screen))
              space-text (if (and spaces-ok spaces (> (length spaces) 0))
                             (str.join ", "
                                       (map (fn [id]
                                              (let [index (and screen-spaces-ok
                                                               screen-spaces
                                                               (hs.fnutils.indexOf screen-spaces
                                                                                   id))]
                                                (if index
                                                    (.. "Desktop " index " of "
                                                        (length screen-spaces)
                                                        " (id " id ")")
                                                    (.. "id " id))))
                                            spaces))
                             "?")
              title (: win :title)
              element (hs.axuielement.windowElement win)
              (tabs-ok tabs) (pcall #(: win :tabCount))
              document (when element (attr element :AXDocument))]
          (help.show {:title (.. "describe-window: "
                                 (one-line (or title "") 60))
                      :lines (concat [[[(if (and title (not= title "")) title
                                            "(untitled)")
                                        :heading]]
                                      ""
                                      (field :App
                                             (if app
                                                 (.. (: app :name) " ("
                                                     (tostring (: app :bundleID))
                                                     ")")
                                                 "?"))
                                      (field :ID (tostring (: win :id)))
                                      (field :Role
                                             (.. (tostring (: win :role)) " / "
                                                 (tostring (: win :subrole))))
                                      (field :Frame (format-value frame))
                                      (field :Screen
                                             (if screen
                                                 (.. (: screen :name) " ("
                                                     (format-value (: screen
                                                                      :frame))
                                                     ")")
                                                 "?"))
                                      (field :Space space-text)
                                      (field :Standard
                                             (yes-no (: win :isStandard)))
                                      (field :Visible
                                             (yes-no (: win :isVisible)))
                                      (field :Minimized
                                             (yes-no (: win :isMinimized)))
                                      (field "Full screen"
                                             (yes-no (: win :isFullScreen)))]
                                     (when (and tabs-ok tabs (> tabs 0))
                                       [(field :Tabs tabs)])
                                     (when (and (= (type document) :string)
                                                (not= document ""))
                                       [(field :Document (one-line document 90))]))})))))

{: describe-key
 : describe-bindings
 : where-is
 : describe-element
 : describe-element-at-pointer
 : describe-mode
 : describe-function
 : describe-variable
 : variables
 : leader-commands
 : apropos-command
 : view-echo-area-messages
 : describe-char
 : describe-app
 : describe-window
 : summary
 : hammerspoon-entries
 : with-menu-entries
 : commands
 : hs-api
 : messages}
