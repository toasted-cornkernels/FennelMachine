(local is (require :lib.testing.assert))
(local datalog (require :lib.datalog))
(local {: map : sort} (require :lib.core))
(local str (require :lib.string))

(fn answers [theory question v]
  "The values of V in the answers to QUESTION, sorted and joined."
  (str.join " "
            (sort (map #(tostring (. $1 v)) (datalog.query theory question)))))

(local family (datalog.theory [[[:parent :alice :bob]]
                               [[:parent :bob :carol]]
                               [[:parent :carol :dave]]
                               [[:ancestor :?a :?b] [:parent :?a :?b]]
                               [[:ancestor :?a :?b]
                                [:parent :?a :?c]
                                [:ancestor :?c :?b]]]))

(describe :datalog (fn []
                     (it "answers facts and recursive rules"
                         (fn []
                           (is.eq? (answers family [:parent :?x :bob] :?x)
                                   :alice :fact)
                           (is.eq? (answers family [:ancestor :alice :?x] :?x)
                                   "bob carol dave" "transitive closure")
                           (is.eq? (answers family [:ancestor :?x :dave] :?x)
                                   "alice bob carol" "bound second argument")))
                     (it "terminates on left-recursive and cyclic rules"
                         (fn []
                           (let [graph (datalog.theory [[[:edge :a :b]]
                                                        [[:edge :b :c]]
                                                        [[:edge :c :a]]
                                                        [[:path :?x :?y]
                                                         [:path :?x :?z]
                                                         [:edge :?z :?y]]
                                                        [[:path :?x :?y]
                                                         [:edge :?x :?y]]])]
                             (is.eq? (answers graph [:path :a :?y] :?y) "a b c"
                                     "every node, around the cycle"))))
                     (it "negates proved literals"
                         (fn []
                           (let [thy (datalog.theory [[[:root :?x]
                                                       [:parent :?x "_"]
                                                       [:not [:parent "_" :?x]]]
                                                      [[:parent :alice :bob]]
                                                      [[:parent :bob :carol]]])]
                             (is.eq? (answers thy [:root :?x] :?x) :alice
                                     "only the one without a parent"))))
                     (it "rejects a predicate depending on itself through :not"
                         (fn []
                           (let [(ok? err) (pcall datalog.theory
                                                  [[[:p :?x]
                                                    [:q :?x]
                                                    [:not [:p :?x]]]])]
                             (is.eq? ok? false :rejected)
                             (is.ok? (err:find :through 1 true) err))))
                     (it "rejects variables bound too late"
                         (fn []
                           (is.eq? (pcall datalog.theory
                                          [[[:p :?x] [:not [:q :?y]] [:r :?y]]])
                                   false "unbound :not")
                           (is.eq? (pcall datalog.theory
                                          [[[:p :?x] [#(> $1 1) :?y] [:q :?y]]])
                                   false "unbound argument")
                           (let [thy (datalog.theory [[[:p :?x :?y] [:q :?x]]
                                                      [[:q 1]]])
                                 (ok? err) (pcall datalog.query thy [:p 1 :?y])]
                             (is.eq? ok? false "head left unbound")
                             (is.ok? (err:find "insufficient binding" 1 true)
                                     err))))
                     (it "lets a question bind a rule's arguments"
                         (fn []
                           (let [thy (datalog.theory [[[:within
                                                        :?host
                                                        :?domain]
                                                       [#(= (: $1 :sub
                                                               (- (length $2)))
                                                            $2)
                                                        :?host
                                                        :?domain]]
                                                      [[:site :?s]
                                                       [:host :?s]
                                                       [:within
                                                        :?s
                                                        :laftel.net]]
                                                      [[:host :www.laftel.net]]
                                                      [[:host :example.com]]])]
                             (is.eq? (answers thy [:site :?s] :?s)
                                     :www.laftel.net :bound)
                             (is.eq? (pcall datalog.query thy
                                            [:within :?h :laftel.net])
                                     false "unbound argument"))))
                     (it "keeps values from the world as values"
                         (fn []
                           (let [titles [:?A :?B "_"]
                                 thy (datalog.theory [[[:title :?t]
                                                       [:window :?w]
                                                       [[#(. titles $1) :?w]
                                                        :?t]]
                                                      [[:blocked :?t]
                                                       [:title :?t]
                                                       [:deny :?t]]
                                                      [[:missing :?x]
                                                       [:window :?w]
                                                       [[#nil :?w] :?x]]
                                                      [[:first :?x]
                                                       [[#(values 1 2)] :?x]]])
                                 with (datalog.with-facts thy
                                        [[:window 1]
                                         [:window 2]
                                         [:window 3]
                                         [:deny :spam]])]
                             (is.eq? (answers with [:title :?t] :?t) "?A ?B _"
                                     "strings that look like variables")
                             (is.eq? (answers with [:blocked :?t] :?t) ""
                                     "match only themselves")
                             (is.eq? (answers with [:missing :?x] :?x) ""
                                     "nil is no answer")
                             (is.eq? (answers with [:first :?x] :?x) :1
                                     "extra values are dropped"))))
                     (it "calls functions as tests and for answers"
                         (fn []
                           (let [thy (datalog.theory [[[:age :alice 30]]
                                                      [[:age :bob 12]]
                                                      [[:adult :?p]
                                                       [:age :?p :?a]
                                                       [#(>= $1 18) :?a]]
                                                      [[:next-year :?p :?b]
                                                       [:age :?p :?a]
                                                       [[#(+ $1 1) :?a] :?b]]])]
                             (is.eq? (answers thy [:adult :?p] :?p) :alice
                                     :test)
                             (is.eq? (answers thy [:next-year :bob :?b] :?b)
                                     :13 :answer))))
                     (it "reaches a function only when the literals before it hold"
                         (fn []
                           (let [calls []
                                 thy (datalog.theory [[[:checked :?x]
                                                       [:wanted :?x]
                                                       [#(do
                                                           (table.insert calls
                                                                         $1)
                                                           true)
                                                        :?x]]])
                                 with (datalog.with-facts thy [[:wanted :b]])]
                             (is.eq? (datalog.holds? with [:checked :b]) true
                                     :holds)
                             (is.eq? (str.join " " calls) :b
                                     "called for :b only")
                             (is.eq? (datalog.holds? thy [:checked :b]) false
                                     "facts don't leak into the original theory"))))
                     (it "unifies with := and compares with :!="
                         (fn []
                           (let [thy (datalog.theory [[[:pair :?x :?y]
                                                       [:item :?x]
                                                       [:item :?y]
                                                       ["!=" :?x :?y]]
                                                      [[:same :?x :?y]
                                                       [:item :?x]
                                                       ["=" :?y :?x]]
                                                      [[:item 1]]
                                                      [[:item 2]]])]
                             (is.eq? (answers thy [:pair 1 :?y] :?y) :2 :differ)
                             (is.eq? (answers thy [:same 2 :?y] :?y) :2
                                     :unified))))))
