(require-macros :lib.clojure)
(require-macros :world-macros)
(local is (require :lib.testing.assert))
(local {: add-hook
        : remove-hook
        : run-hooks
        : hook-functions
        : hooked?
        : define-hook
        : hook-doc
        : hook-names} (require :lib.hooks))

(local datalog (require :lib.datalog))
(local {: map : sort} (require :lib.core))
(local str (require :lib.string))

(describe :Hooks (fn []
                   (it "adds, orders, removes and runs functions"
                       (fn []
                         (let [ran []
                               a #(table.insert ran (.. :a $1 $2))
                               b #(table.insert ran (.. :b $1))
                               c #(error :boom)]
                           (add-hook :test-hook a)
                           (add-hook :test-hook a)
                           (add-hook :test-hook c)
                           (add-hook :test-hook b :first)
                           (is.eq? (length (hook-functions :test-hook)) 3
                                   "added once each")
                           (run-hooks :test-hook 1 2)
                           (is.eq? (str.join " " ran) "b1 a12"
                                   "in order, with arguments, past an error")
                           (doseq [f [a b c]] (remove-hook :test-hook f))
                           (is.eq? (hooked? :test-hook) false :removed))))
                   (it "asks a body of literals"
                       (fn []
                         (let [thy (datalog.theory [[[:parent :alice :bob]]
                                                    [[:parent :bob :carol]]])]
                           (is.eq? (str.join " "
                                             (sort (map #(.. $1.?x ">" $1.?z)
                                                        (datalog.ask thy
                                                                     [[:parent
                                                                       :?x
                                                                       :?y]
                                                                      [:parent
                                                                       :?y
                                                                       :?z]]))))
                                   :alice>carol "a join")
                           (is.eq? (pcall datalog.ask thy
                                          [[:not [:parent :?x :bob]]])
                                   false "checked as a rule's body"))))
                   (it "documents hooks and lists them for describe-variable"
                       (fn []
                         (define-hook :test-documented-hook "Run in tests.")
                         (add-hook :test-undocumented-hook #nil)
                         (is.eq? (hook-doc :test-documented-hook)
                                 "Run in tests." :hook-doc)
                         (is.eq? (hook-doc :test-undocumented-hook) nil
                                 "no doc")
                         (let [names (hook-names)
                               index (collect [i n (ipairs names)] n i)]
                           (is.ok? (and (. index :test-documented-hook)
                                        (. index :test-undocumented-hook))
                                   "defined and added hooks")
                           (is.eq? (str.join " " names)
                                   (str.join " " (sort (map #$1 names))) :sorted))
                         (remove-hook :test-undocumented-hook
                                      (. (hook-functions :test-undocumented-hook)
                                         1))))
                   (it "describes minor modes' hooks and the config's variables"
                       (fn []
                         (let [vars ((. (require :describe) :variables))
                               by-name (collect [_ v (ipairs vars)] v.name v)
                               on (. by-name :vpn-mode-on-hook)]
                           (is.eq? (?. on :kind) :hook "a minor mode's hook")
                           (is.ok? (?. on :doc)
                                   "documented by define-minor-hooks")
                           (is.eq? (?. by-name :call-mode-hook :kind) :hook
                                   "a global minor mode's hook")
                           (is.eq? (?. by-name "config:hyper" :kind) :variable
                                   "a config option")
                           (is.eq? (. by-name "describe:describe-variable") nil
                                   "functions are left out"))))
                   (it "binds variables in when-holds, if-holds and doq"
                       (fn []
                         (let [sums []]
                           (doq [[[#(values 1 2)] ?a ?b] [#(< $1 $2) ?a ?b]]
                                (table.insert sums (+ ?a ?b)))
                           (is.eq? (str.join " " sums) :3 :doq)
                           (is.eq? (when-holds [[[#(values 5)] ?x]] (* ?x 2))
                                   10 :when-holds)
                           (is.eq? (if-holds [[[#nil] ?x]] :yes :no) :no
                                   "if-holds, else")
                           (is.eq? (if-holds [[[#(values 1 2)] _ ?y]] ?y :no) 2
                                   "if-holds with _"))))))

(local world (require :world))

(describe :World (fn []
                   (it "tells a title's language by its script"
                       (fn []
                         (is.eq? (world.title-language "'絕': 네이버 한자사전")
                                 :ko :Hangul)
                         (is.eq? (world.title-language "ニュース - 東京")
                                 :ja :kana)
                         (is.eq? (world.title-language "東京大学") nil
                                 "kanji alone")
                         (is.eq? (world.title-language "Start Page") nil
                                 :English)
                         (is.eq? (world.title-language "가 hello") nil
                                 "one Hangul character")))
                   (it "tells a host's language by its country domain"
                       (fn []
                         (is.eq? (world.host-language :www.naver.co.kr) :ko
                                 :.kr)
                         (is.eq? (world.host-language :www.yahoo.co.jp) :ja
                                 :.jp)
                         (is.eq? (world.host-language :example.com) nil :.com)))
                   (it "knows VPN sites and their regions"
                       (fn []
                         (is.eq? (. (world.ask [[:vpn-site
                                                 :laftel.net
                                                 :?region]])
                                    1 :?region)
                                 :KR :Laftel)))))
