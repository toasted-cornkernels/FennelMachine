"
A small Datalog, answering queries top-down with tabling (SLG resolution):
recursive rules terminate, and a rule's body is solved left to right and only
as far as it succeeds, so a costly check can wait until the cheap ones pass.

A literal is a vector, [:parent :?x :bob]: a predicate, then its terms. In
rules and questions, a string starting with `?` is a variable, `_` a fresh
variable wherever it appears, and anything else a constant; facts and the
values functions return are always constants. A rule is [head & body], and a fact a
rule without a body. Besides literals, a body can hold:

- [:not literal], which succeeds when LITERAL can't be proved. Its variables
  must be bound by then, except for `_`s, which stand for any value, and no
  predicate may depend on itself through a :not (stratified negation).
- [:= a b], which unifies A and B, and [:!= a b], which succeeds when the two,
  bound by then, differ.
- [f & args], which calls the function F with the values of ARGS, bound by
  then, and succeeds when it returns a true value, and [[f & args] & answers],
  which binds ANSWERS to the values F returns, as Datomic's function
  expressions do; a nil value is no answer. F is called each time the body
  reaches it, so it can look at the world.

A variable of a rule's head counts as bound in its body, since a question can
bind it, as with Datomic's rule arguments; a question that doesn't, when the
body needs it, is an error, insufficient binding.

(theory rules) checks the rules and indexes them, (with-facts theory facts)
adds facts for a query, and (query theory question) answers it.
"

;; The engine is a port of Racket's datalog (https://github.com/racket/datalog,
;; runtime.rkt and private/), by Jay McCarthy, once structurally based on John
;; Ramsdell's Datalog library, and following W. Chen and D. S. Warren's
;; "Tabled Evaluation with Delaying for General Logic Programs". Negation, the
;; safety checks of bodies, and functions solved in place rather than tabled
;; are additions; functions are written as in Datomic. Racket's datalog is under the MIT license:
;;
;;   Copyright (c) 2010-2022 Jay McCarthy and the Racket contributors.
;;
;;   Permission is hereby granted, free of charge, to any person obtaining a
;;   copy of this software and associated documentation files (the
;;   "Software"), to deal in the Software without restriction, including
;;   without limitation the rights to use, copy, modify, merge, publish,
;;   distribute, sublicense, and/or sell copies of the Software, and to permit
;;   persons to whom the Software is furnished to do so, subject to the
;;   following conditions:
;;
;;   The above copyright notice and this permission notice shall be included
;;   in all copies or substantial portions of the Software.
;;
;;   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
;;   OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN
;;   NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
;;   DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
;;   OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE
;;   USE OR OTHER DEALINGS IN THE SOFTWARE.

(require-macros :lib.clojure)
(local {: map
        : filter
        : mapcat
        : reduce
        : some
        : every?
        : distinct
        : subvec
        : assoc
        : assoc!
        : conj!
        : update
        : conj
        : concat
        : empty?} (require :lib.core))

(local str (require :lib.string))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Terms and literals
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Variables are tables of their own, made when rules and questions are read,
;; so that a value from the world, such as a window titled "?", is never taken
;; for one.
(local var-meta {:__tostring #$1.name :__fennelview #$1.name})

(fn make-var [name ?anonymous]
  (setmetatable {: name :anonymous? ?anonymous} var-meta))

(fn var? [t]
  "Whether the term T is a variable."
  (= (getmetatable t) var-meta))

(fn named-var? [t]
  (and (var? t) (not t.anonymous?)))

(fn kind [lit]
  (let [head (. lit 1)]
    (if (or (= (type head) :function)
            (and (= (type head) :table) (= (type (. head 1)) :function)))
        :external
        (= head :not)
        :not
        (= head "=")
        "="
        (= head "!=")
        "!="
        :literal)))

(fn map-from [f v start]
  (fcollect [i 1 (length v)]
    (if (< i start) (. v i) (f (. v i)))))

(fn map-terms [f lit]
  "LIT with F applied to each of its terms, leaving predicates and functions."
  (case (kind lit)
    :not [:not (map-terms f (. lit 2))]
    :external (if (= (type (. lit 1)) :function) (map-from f lit 2)
                  (fcollect [i 1 (length lit)]
                    (if (= i 1) (map-from f (. lit 1) 2) (f (. lit i)))))
    _ (map-from f lit 2)))

(fn terms-of [lit]
  "LIT's terms."
  (case (kind lit)
    :not (terms-of (. lit 2))
    :external (if (= (type (. lit 1)) :function) (subvec lit 1)
                  (concat (subvec (. lit 1) 1) (subvec lit 1)))
    _ (subvec lit 1)))

(fn show-term [t]
  (if (var? t) t.name
      (= (type t) :function) "#<fn>"
      (= (type t) :string) (.. ":" t)
      (= (type t) :table) (.. "[" (str.join " " (map show-term t)) "]")
      (tostring t)))

(fn show [lit]
  (show-term lit))

(fn literal-key [lit]
  "The predicate of LIT and its arity, as parent/2."
  (.. (tostring (. lit 1)) "/" (- (length lit) 1)))

(fn vars-of [lits]
  "The variables in LITS, with repeats."
  (filter var? (mapcat terms-of lits)))

(fn split-answers [lit]
  "An external LIT's function, its argument terms and its answer terms, or nil
  when it's a test."
  (let [head (. lit 1)]
    (if (= (type head) :function) (values head (subvec lit 1) nil)
        (values (. head 1) (subvec head 1) (subvec lit 1)))))

(fn parse [lits]
  "LITS, literals, with each ?name made a variable, the same one throughout
  LITS, and each _ a variable of its own. Variables already made are kept."
  (let [named {}
        term #(if (= $1 "_") (make-var "_" true)
                  (and (= (type $1) :string) (= ($1:sub 1 1) "?"))
                  (or (. named $1) (let [v (make-var $1)]
                                     (tset named $1 v)
                                     v)) $1)]
    (map #(map-terms term $1) lits)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Unification (private/unify.rkt, private/subst.rkt)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn walk [env t]
  (if (and (var? t) (not= nil (. env t))) (walk env (. env t)) t))

(fn unify-term [env a b]
  "ENV extended so that the terms A and B are equal, or nil if they can't be."
  (let [a (walk env a)
        b (walk env b)]
    (if (= a b) env
        (var? a) (assoc env a b)
        (var? b) (assoc env b a)
        nil)))

(fn unify-terms [env as bs]
  (when (= (length as) (length bs))
    (loop [env env i 1]
          (if (or (= env nil) (> i (length as))) env
              (recur (unify-term env (. as i) (. bs i)) (+ i 1))))))

(fn subst [env lit]
  "LIT with the variables ENV binds replaced."
  (map-terms #(walk env $1) lit))

(fn subst-clause [env {: head : body}]
  {:head (subst env head) :body (map #(subst env $1) body)})

(fn rename [clause]
  "CLAUSE with its variables renamed apart."
  (let [vars (distinct (vars-of [clause.head (table.unpack clause.body)]))]
    (subst-clause (reduce #(assoc! $1 $2 (make-var $2.name $2.anonymous?)) {}
                          vars) clause)))

(fn term-key [t]
  (if (= (type t) :number) (string.format "n%.17g" t)
      (= (type t) :string) (.. :s t)
      (.. (type t) (tostring t))))

(fn variant-key [lit]
  "A key shared by the literals equal to LIT up to renaming its variables
  (private/variant.rkt)."
  (let [{: parts} (reduce (fn [{: parts : seen} t]
                            (if (var? t)
                                (let [n (or (. seen t) (+ 1 (length parts)))]
                                  {:parts (conj! parts (.. "?" n))
                                   :seen (assoc! seen t n)})
                                {:parts (conj! parts (term-key t)) : seen}))
                          {:parts [] :seen {}} lit)]
    (table.concat parts "\000")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Theories
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn check-body [rule]
  "Error unless every variable of a :not or :!=, and of an external's
  arguments, is bound by the literals before it or by the head, which a
  question can bind, as Datomic's rule arguments are. Whether the question
  does is checked as the rule is used."
  (let [[head & body] rule
        bound-vars (fn [bound terms]
                     (every? #(or (not (var? $1)) (. bound $1)) terms))
        bind (fn [bound terms]
               (reduce #(if (var? $2) (assoc $1 $2 true) $1) bound terms))
        fail #(error (.. "datalog: " $1 " in " (show rule)) 0)]
    (when (not= (kind head) :literal)
      (fail "a rule's head must be a literal"))
    (reduce (fn [bound lit]
              (case (kind lit)
                :literal (bind bound (terms-of lit))
                :not (if (not= (kind (. lit 2)) :literal)
                         (fail "only a literal can be negated")
                         (not (bound-vars bound
                                          (filter named-var? (terms-of lit))))
                         (fail "a variable of a :not is unbound")
                         bound)
                "!=" (if (bound-vars bound (terms-of lit)) bound
                         (fail "a variable of a :!= is unbound"))
                "=" (if (or (bound-vars bound [(. lit 2)])
                            (bound-vars bound [(. lit 3)]))
                        (bind bound (terms-of lit))
                        (fail "both sides of a := are unbound"))
                :external (let [(_ args answers) (split-answers lit)]
                            (if (bound-vars bound args)
                                (bind bound (or answers []))
                                (fail "an argument of a function is unbound")))))
            (bind {} (terms-of head)) body)
    rule))

(fn depends-on [rules]
  "Each predicate's dependencies in RULES: {key [[key negated?] ...]}."
  (reduce (fn [graph [head & body]]
            (reduce (fn [graph lit]
                      (case (kind lit)
                        :literal (update graph (literal-key head)
                                         #(conj (or $1 [])
                                                [(literal-key lit) false]))
                        :not (update graph (literal-key head)
                                     #(conj (or $1 [])
                                            [(literal-key (. lit 2)) true]))
                        _ graph)) graph body)) {} rules))

(fn reaches? [graph from to]
  "Whether the predicate TO can be reached from FROM in GRAPH."
  (loop [stack [from] seen {}]
        (if (empty? stack)
            false
            (let [key (. stack (length stack))
                  stack (subvec stack 0 (- (length stack) 1))]
              (if (= key to)
                  true
                  (. seen key)
                  (recur stack seen)
                  (recur (reduce #(conj $1 (. $2 1)) stack
                                 (or (. graph key) []))
                         (assoc seen key true)))))))

(fn check-strata [rules]
  "Error if a predicate depends on itself through a :not."
  (let [graph (depends-on rules)]
    (each [from edges (pairs graph)]
      (each [_ [to negated?] (ipairs edges)]
        (when (and negated? (reaches? graph to from))
          (error (.. "datalog: " from " depends on itself through [:not " to
                     "]") 0))))
    rules))

(fn index [theory clauses]
  (reduce (fn [theory clause]
            (update theory (literal-key clause.head) #(conj (or $1 []) clause)))
          theory clauses))

(fn theory [rules]
  "A theory from RULES, [head & body] vectors, after checking that each binds
  its variables in time and that no predicate depends on itself through a
  :not."
  (let [rules (check-strata (map #(check-body (parse $1)) rules))]
    (index {} (map (fn [[head & body]] {: head : body}) rules))))

(fn with-facts [theory facts]
  "THEORY with FACTS added: literals taken as they are, so a string starting
  with ? is a value in them, not a variable."
  (index theory (map (fn [fact] {:head fact :body []}) facts)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proving (runtime.rkt)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn ground! [terms what lit]
  "Error unless TERMS, of LIT, are bound but for _s: a question left a variable
  of a rule's head unbound that WHAT needs."
  (when (some named-var? terms)
    (error (.. "datalog: insufficient binding for " what ": " (show lit)) 0)))

(fn prove [theory question]
  "The instances of QUESTION, a literal, that THEORY proves."
  ;; The tables of subgoals and their answers are built in place, as Racket's
  ;; are, and dropped when this returns.
  (let [[question] (parse [question])
        subgoals {}
        rest-of (fn [env clause]
                  (subst-clause env
                                {:head clause.head
                                 :body (subvec clause.body 1)}))]
    (var add-clause! nil)

    (fn resolve [clause fact]
      "CLAUSE with its first literal resolved against FACT, ground, or nil."
      (when-let [env (unify-terms {} (. clause.body 1) fact)]
                (rest-of env clause)))

    (fn fact! [subgoal lit]
      (ground! (terms-of lit) "a fact" lit)
      (let [key (variant-key lit)]
        (when (not (. subgoal.seen key))
          (tset subgoal.seen key true)
          (conj! subgoal.facts lit)
          (for [i 1 (length subgoal.waiters)]
            (let [[waiting clause] (. subgoal.waiters i)]
              (when-let [resolved (resolve clause lit)]
                        (add-clause! waiting resolved)))))))

    (fn search! [subgoal]
      (let [question subgoal.question]
        (each [_ clause (ipairs (or (. theory (literal-key question)) []))]
          (let [renamed (rename clause)]
            (when-let [env (unify-terms {} question renamed.head)]
                      (add-clause! subgoal (subst-clause env renamed)))))))

    (fn rule! [subgoal clause selected]
      (let [key (variant-key selected)
            existing (. subgoals key)]
        (if existing
            (do
              (conj! existing.waiters [subgoal clause])
              (for [i 1 (length existing.facts)]
                (when-let [resolved (resolve clause (. existing.facts i))]
                          (add-clause! subgoal resolved))))
            (let [new {:question selected
                       :facts []
                       :seen {}
                       :waiters [[subgoal clause]]}]
              (tset subgoals key new)
              (search! new)))))

    (fn external! [subgoal clause selected]
      (let [(f args answers) (split-answers selected)]
        (ground! args "a function's arguments" selected)
        (let [results (table.pack (f (table.unpack args)))]
          (if (not answers)
              (when (. results 1)
                (add-clause! subgoal (rest-of {} clause)))
              ;; A function answering nil, or fewer values than asked, has no
              ;; answer; values past those asked for are dropped.
              (when-let [env
                         (and (every? #(not= nil (. results $1))
                                      (fcollect [i 1 (length answers)] i))
                              (unify-terms {} answers
                                           (fcollect [i 1 (length answers)]
                                             (. results i))))]
                        (add-clause! subgoal (rest-of env clause)))))))

    (set add-clause!
         (fn [subgoal clause]
           (let [selected (. clause.body 1)]
             (case (and selected (kind selected))
               nil (fact! subgoal clause.head)
               :literal (rule! subgoal clause selected)
               :external (external! subgoal clause selected)
               :not (do
                      (ground! (terms-of selected) "a :not" selected)
                      (when (empty? (prove theory (. selected 2)))
                        (add-clause! subgoal (rest-of {} clause))))
               "=" (when-let [env
                              (unify-term {} (. selected 2) (. selected 3))]
                             (add-clause! subgoal (rest-of env clause)))
               "!=" (do
                      (ground! (terms-of selected) "a :!=" selected)
                      (when (not= (. selected 2) (. selected 3))
                        (add-clause! subgoal (rest-of {} clause))))))))
    (let [top {: question :facts [] :seen {} :waiters []}]
      (tset subgoals (variant-key question) top)
      (search! top)
      top.facts)))

(fn query [theory question]
  "The ways THEORY proves QUESTION, a literal, each a map from the names of
  QUESTION's variables, such as :?x, to their values."
  (let [[question] (parse [question])]
    (map (fn [answer]
           (let [env (unify-terms {} question answer)]
             (reduce #(if $2.anonymous? $1 (assoc $1 $2.name (walk env $2))) {}
                     (vars-of [question])))) (prove theory question))))

(fn holds? [theory question]
  "Whether THEORY proves QUESTION, a literal."
  (not (empty? (prove theory question))))

(fn ask [theory body]
  "The ways THEORY proves BODY, literals as in a rule's body, each a map from
  the names of their variables to values. BODY is checked as a rule's is, its
  variables bound only by its own literals."
  (let [body (parse body)
        vars (distinct (filter named-var? (vars-of body)))
        question (concat [:datalog/ask] vars)]
    (check-body (concat [[:datalog/ask]] body))
    (map (fn [answer]
           (reduce #(assoc $1 (. vars $2 :name) (. answer (+ $2 1))) {}
                   (fcollect [i 1 (length vars)] i)))
         (prove (index theory [{:head question : body}]) question))))

{: theory : with-facts : prove : query : holds? : ask : var?}
