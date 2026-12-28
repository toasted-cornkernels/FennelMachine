"
A small Datalog, answering queries top-down with tabling (SLG resolution):
recursive rules terminate, and a rule's body is solved left to right and only
as far as it succeeds, so a costly check can wait until the cheap ones pass.

A literal is a vector, [:parent :?x :bob]: a predicate, then its terms. A
string starting with `?` is a variable, `_` a fresh variable wherever it
appears, and anything else a constant. A rule is [head & body], and a fact a
rule without a body. Besides literals, a body can hold:

- [:not literal], which succeeds when LITERAL can't be proved. Its variables
  must be bound by then, except for `_`s, which stand for any value, and no
  predicate may depend on itself through a :not (stratified negation).
- [:= a b], which unifies A and B, and [:!= a b], which succeeds when the two,
  bound by then, differ.
- [f & args], which calls the function F with the values of ARGS, bound by
  then, and succeeds when it returns a true value, and [[f & args] & answers],
  which binds ANSWERS to the values F returns, as Datomic's function
  expressions do. F is called each time the body reaches it, so it can look at
  the world.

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
        : empty?
        : atom
        : deref
        : swap!
        : inc} (require :lib.core))

(local str (require :lib.string))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Terms and literals
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn var? [t]
  "Whether the term T is a variable."
  (and (= (type t) :string) (= (t:sub 1 1) "?")))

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

(fn show [lit]
  (.. "[" (str.join " " (map #(if (= (type $1) :table) (show $1)
                                  (= (type $1) :function) "#<fn>"
                                  (= (type $1) :string) (.. ":" $1)
                                  (tostring $1))
                             lit)) "]"))

(fn literal-key [lit]
  "The predicate of LIT and its arity, as parent/2."
  (.. (tostring (. lit 1)) "/" (- (length lit) 1)))

(fn vars-of [x]
  "The variables in X, a term or a literal, with repeats."
  (if (= (type x) :table) (mapcat vars-of x)
      (var? x) [x]
      []))

(fn split-answers [lit]
  "An external LIT's function, its argument terms and its answer terms, or nil
  when it's a test."
  (let [head (. lit 1)]
    (if (= (type head) :function) (values head (subvec lit 1) nil)
        (values (. head 1) (subvec head 1) (subvec lit 1)))))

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

(fn subst [env x]
  "X, a term or a literal, with the variables ENV binds replaced."
  (if (= (type x) :table) (map #(subst env $1) x) (walk env x)))

(fn subst-clause [env {: head : body}]
  {:head (subst env head) :body (map #(subst env $1) body)})

(fn rename [clause fresh]
  "CLAUSE with its variables renamed apart, through FRESH."
  (let [vars (distinct (mapcat vars-of [clause.head (table.unpack clause.body)]))]
    (subst-clause (reduce #(assoc! $1 $2 (fresh $2)) {} vars) clause)))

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

(fn anonymous? [t]
  (and (var? t) (= (t:sub 1 2) "?_")))

(fn anonymize [rule n]
  "RULE with each _ replaced by a variable of its own, numbered from N."
  (let [counter (atom n)
        fresh #(if (= $1 "_") (.. "?_" (deref (swap! counter inc))) $1)]
    (fn walk-term [x]
      (if (= (type x) :table) (map walk-term x) (fresh x)))

    (map walk-term rule)))

(fn check-body [rule]
  "Error unless every variable of RULE's head, of a :not or :!=, and of an
  external's arguments is bound by the literals before it (Racket's
  safe-clause?, made stricter for what it doesn't have)."
  (let [[head & body] rule
        bound-vars (fn [bound terms]
                     (every? #(or (not (var? $1)) (. bound $1)) terms))
        bind (fn [bound terms]
               (reduce #(if (var? $2) (assoc $1 $2 true) $1) bound terms))
        fail #(error (.. "datalog: " $1 " in " (show rule)) 0)
        bound (reduce (fn [bound lit]
                        (case (kind lit)
                          :literal (bind bound lit)
                          :not (if (not= (kind (. lit 2)) :literal)
                                   (fail "only a literal can be negated")
                                   (not (bound-vars bound
                                                    (filter #(not (anonymous? $1))
                                                            (. lit 2))))
                                   (fail "a variable of a :not is unbound")
                                   bound)
                          "!=" (if (bound-vars bound lit) bound
                                   (fail "a variable of a :!= is unbound"))
                          "=" (if (or (bound-vars bound [(. lit 2)])
                                      (bound-vars bound [(. lit 3)]))
                                  (bind bound lit)
                                  (fail "both sides of a := are unbound"))
                          :external (let [(_ args answers) (split-answers lit)]
                                      (if (bound-vars bound args)
                                          (bind bound (or answers []))
                                          (fail "an argument of a function is unbound")))))
                      {} body)]
    (when (= (type (. head 1)) :function)
      (fail "a rule's head must be a literal"))
    (when (not (bound-vars bound head))
      (fail "a variable of the head isn't bound by the body"))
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
  (let [rules (check-strata (map #(check-body (anonymize $1 0)) rules))]
    (index {} (map (fn [[head & body]] {: head : body}) rules))))

(fn with-facts [theory facts]
  "THEORY with FACTS, ground literals, added."
  (when-let [open (some #(when (some var? $1) $1) facts)]
            (error (.. "datalog: a fact has a variable: " (show open)) 0))
  (index theory (map (fn [fact] {:head fact :body []}) facts)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proving (runtime.rkt)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn prove [theory question]
  "The instances of QUESTION, a literal, that THEORY proves."
  ;; The tables of subgoals and their answers are built in place, as Racket's
  ;; are, and dropped when this returns.
  (let [subgoals {}
        counter (atom 0)
        fresh #(.. $1 "#" (deref (swap! counter inc)))
        rest-of (fn [env clause]
                  (subst-clause env
                                {:head clause.head
                                 :body (subvec clause.body 1)}))]
    (var add-clause! nil)

    (fn resolve [clause fact]
      "CLAUSE with its first literal resolved against FACT, or nil."
      (when-let [env
                 (unify-terms {} (. clause.body 1)
                              (subst (reduce #(assoc! $1 $2 (fresh $2)) {}
                                             (vars-of fact))
                                     fact))]
                (rest-of env clause)))

    (fn fact! [subgoal lit]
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
          (let [renamed (rename clause fresh)]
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
      (let [(f args answers) (split-answers selected)
            results (table.pack (f (table.unpack args)))]
        (if (not answers)
            (when (. results 1)
              (add-clause! subgoal (rest-of {} clause)))
            (when-let [env
                       (unify-terms {} answers
                                    (fcollect [i 1 results.n]
                                      (. results i)))]
                      (add-clause! subgoal (rest-of env clause))))))

    (set add-clause!
         (fn [subgoal clause]
           (let [selected (. clause.body 1)]
             (case (and selected (kind selected))
               nil (fact! subgoal clause.head)
               :literal (rule! subgoal clause selected)
               :external (external! subgoal clause selected)
               :not (when (empty? (prove theory (. selected 2)))
                      (add-clause! subgoal (rest-of {} clause)))
               "=" (when-let [env
                              (unify-term {} (. selected 2) (. selected 3))]
                             (add-clause! subgoal (rest-of env clause)))
               "!=" (when (not= (. selected 2) (. selected 3))
                      (add-clause! subgoal (rest-of {} clause)))))))
    (let [top {: question :facts [] :seen {} :waiters []}]
      (tset subgoals (variant-key question) top)
      (search! top)
      top.facts)))

(fn query [theory question]
  "The ways THEORY proves QUESTION, a literal, each a map from QUESTION's
  variables to their values."
  (map (fn [answer]
         (let [env (unify-terms {} question answer)]
           (reduce #(assoc $1 $2 (walk env $2)) {} (vars-of question))))
       (prove theory question)))

(fn holds? [theory question]
  "Whether THEORY proves QUESTION, a literal."
  (not (empty? (prove theory question))))

{: theory : with-facts : prove : query : holds? : var?}
