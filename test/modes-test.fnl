(local is (require :lib.testing.assert))
(local modes (require :lib.modes))
(local {: map : find-first} (require :lib.core))
(local str (require :lib.string))

(fn keys-of [nodes]
  (str.join " " (map #$1.key nodes)))

(fn node [nodes key]
  (find-first #(= $1.key key) nodes))

(describe :Modes (fn []
                   (it "layers keymaps like derived modes"
                       (fn []
                         (let [parent [{:key :l :command :parent.l}
                                       {:key :b
                                        :title :tabs
                                        :items [{:key :n :command :parent.new}
                                                {:key :u
                                                 :command :parent.reopen}]}]
                               child [{:key :l :command :child.l}
                                      {:key :b
                                       :title :tabs
                                       :items [{:key :n :command :child.new}]}
                                      {:key :q :command :child.q}]
                               merged (modes.merge-keymaps parent child)
                               tabs (node merged :b)]
                           (is.eq? (keys-of merged) "l b q"
                                   "parent order, new last")
                           (is.eq? (. (node merged :l) :command) :child.l
                                   "child wins")
                           (is.eq? (keys-of tabs.items) "n u" "prefixes merge")
                           (is.eq? (. (node tabs.items :n) :command) :child.new
                                   "child wins inside prefixes")
                           (is.eq? (. (node tabs.items :u) :command)
                                   :parent.reopen "inherited inside prefixes")
                           (is.eq? (length parent) 2 "parent untouched"))))
                   (it "tells chords apart by modifiers"
                       (fn []
                         (let [merged (modes.merge-keymaps [{:key :t
                                                             :command :plain}]
                                                           [{:key :t
                                                             :mods [:shift]
                                                             :command :shifted}])]
                           (is.eq? (length merged) 2 "both kept"))))
                   (it "derives Safari from browser-mode"
                       (fn []
                         (let [safari (find-first #(= $1.id :safari-mode)
                                                  (modes.all-modes))
                               keymap (modes.keymap-of safari)
                               tabs (node keymap :b)]
                           (is.eq? (str.join " "
                                             (map #$1.id (modes.lineage safari)))
                                   "browser-mode safari-mode" :lineage)
                           (is.eq? (. (node keymap :l) :command)
                                   :safari.focus-address "Safari's own key")
                           (is.eq? (. (node keymap :l) :from) :safari-mode
                                   "own key's origin")
                           (is.eq? (. (node tabs.items :u) :command)
                                   :browser.tab.reopen "inherited key")
                           (is.eq? (. (node tabs.items :u) :from) :browser-mode
                                   "inherited key's origin")
                           (is.eq? (. (node (modes.keymap-of safari
                                                             (modes.minor-modes-of safari))
                                            :q)
                                      :command)
                                   :safari.view.reader
                                   "Reader's keys over Safari's"))))
                   (it "lists the global minor modes that are on"
                       (fn []
                         (is.eq? (keys-of (map #{:key $1.title}
                                               (modes.active-global-minor-modes [{:title :DND
                                                                                  :on? #true}
                                                                                 {:title :Awake
                                                                                  :on? #false}
                                                                                 {:title :Broken
                                                                                  :on? #(error :boom)}
                                                                                 {:title :ClipPause
                                                                                  :on? #true}])))
                                 "DND ClipPause" "errors count as off")))
                   (it "asks minor modes' :when bodies"
                       (fn []
                         (let [rules [[[:shows :?app :?site]
                                       [:host :?app :?site]]
                                      [[:host :safari :laftel.net]]
                                      [[:quiet]]]
                               laftel (modes.with-when rules
                                        {:title :Laftel
                                         :when [[:shows :?app :laftel.net]]})
                               quiet (modes.with-when rules
                                       {:title :Quiet :when [[:quiet]]}
                                       true)
                               broken (modes.with-when rules
                                        {:title :Broken
                                         :when [[:not [:host :?a :?b]]]}
                                        true)
                               plain {:title :Plain :on? #true}]
                           (is.eq? (laftel.on? :safari) true "local, on")
                           (is.eq? (laftel.on? :firefox) false "local, off")
                           (is.eq? (quiet.on?) true :global)
                           (is.eq? (broken.on?) false "a broken rule is off")
                           (is.eq? (modes.with-when rules plain) plain
                                   ":on? is kept"))))
                   (it "names minor modes' hooks as Emacs does"
                       (fn []
                         (is.eq? (modes.hook-name {:title :ClipPause} :-on-hook)
                                 :clip-pause-mode-on-hook "kebab case")
                         (is.eq? (modes.hook-name {:title :DND} :-hook)
                                 :dnd-mode-hook "an acronym")))
                   (it "runs minor-mode hooks only on transitions"
                       (fn []
                         (let [laftel {:title :Laftel}
                               reader {:title :Reader}
                               gone {:title :Gone}
                               hooks-of (fn [active states]
                                          (str.join " "
                                                    (map (fn [[on? minor app]]
                                                           (.. (if on? :on
                                                                   :off)
                                                               ":" minor.title
                                                               ":"
                                                               (tostring app)))
                                                         (modes.hook-transitions active
                                                                                 states))))]
                           (is.eq? (hooks-of {}
                                             [{:key :s/Laftel
                                               :minor laftel
                                               :app :safari
                                               :on? true}])
                                   "on:Laftel:safari" "turning on")
                           (is.eq? (hooks-of {:s/Laftel laftel}
                                             [{:key :s/Laftel
                                               :minor laftel
                                               :app :safari
                                               :on? true}])
                                   "" "staying on")
                           (is.eq? (hooks-of {:s/Laftel laftel}
                                             [{:key :s/Laftel
                                               :minor laftel
                                               :on? false}])
                                   "off:Laftel:nil" "app quit")
                           (is.eq? (hooks-of {:s/Gone gone}
                                             [{:key :s/Reader
                                               :minor reader
                                               :app :safari
                                               :on? false}])
                                   "off:Gone:nil" "mode gone"))))
                   (it "reads hosts from Safari's address field"
                       (fn []
                         (let [safari (require :safari)]
                           (is.eq? (safari.host "https://www.Laftel.net:443/x?y")
                                   :www.laftel.net "scheme, port and path")
                           (is.eq? (safari.host :laftel.net/item/1) :laftel.net
                                   "no scheme")
                           (is.eq? (safari.host "search words") :search
                                   "search text"))))))
