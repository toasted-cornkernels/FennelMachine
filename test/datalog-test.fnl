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
                                          [[[:p :?x] [:not [:q :?x]]]])
                                   false "unbound :not")
                           (is.eq? (pcall datalog.theory
                                          [[[:p :?x :?y] [:q :?x]]])
                                   false "unbound head")
                           (is.eq? (pcall datalog.theory
                                          [[[:p :?x] [#(> $1 1) :?x] [:q :?x]]])
                                   false "unbound argument")))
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
