"
Clojure macros that Fennel has no direct equivalent of: if-let and kin,
condp, cond->, as->, doseq, forv (Clojure's `for`), loop/recur, into,
defmulti/defmethod.

    (require-macros :lib.clojure)

Where Fennel has a form of its own, use it instead: fn and lambda (not defn),
local (not def), var and set (not declare), (local x (require ...)) (not ns),
if (not cond), -?> (not some->), for (not dotimes), (when (not ...)).
"

(local core-path :lib.core)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn core-fn [name]
  "The core function NAME, looked up where the macro expands: in
  package.loaded, as Hammerspoon's `require` is slow, sorting every loaded
  module's name on each call."
  `(. (or (. package.loaded ,core-path) (require ,core-path)) ,name))

(fn keyword? [x v]
  (and (= (type x) :string) (or (= v nil) (= x v))))

(fn pairs-of [seq]
  (fcollect [i 1 (length seq) 2]
    [(. seq i) (. seq (+ i 1))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Destructuring
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn translate-binding [binding defaults]
  "Fennel's form of Clojure's destructuring BINDING: {:keys [a b] :or {a 1}
  :as m} becomes {:a a :b b &as m}, the :or defaults collected in DEFAULTS.
  Vectors are walked; anything else stays."
  (if (and (table? binding) (not (sym? binding)) (not (list? binding))
           (not (sequence? binding))
           (or binding.keys binding.strs binding.as binding.or))
      (let [out {}]
        (each [_ k (ipairs (or binding.keys binding.strs []))]
          (tset out (tostring k) k))
        (each [k v (pairs binding)]
          (when (and (not= k :keys) (not= k :strs) (not= k :as) (not= k :or))
            (tset out k (translate-binding v defaults))))
        (when binding.as (tset out (sym :&as) binding.as))
        (when binding.or
          (each [k v (pairs binding.or)]
            (table.insert defaults [k v])))
        out)
      (sequence? binding)
      (let [out (sequence)]
        (each [i b (ipairs binding)]
          (tset out i (translate-binding b defaults)))
        out)
      binding))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Multimethods
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn defmulti [name dispatch]
  "A function calling the method `defmethod` registered for (DISPATCH args),
  or for :default."
  `(local ,name
          (setmetatable {:methods {}}
                        {:__call (fn [self# ...]
                                   (let [v# (,dispatch ...)
                                         m# (or (. self#.methods v#)
                                                (. self#.methods :default))]
                                     (if m#
                                         (m# ...)
                                         (error (.. ,(tostring name)
                                                    ": no method for "
                                                    (tostring v#))))))})))

(fn defmethod [name dispatch-value args ...]
  `(tset (. ,name :methods) ,dispatch-value (fn ,args ,...)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Conditionals
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn if-let [[binding value] then ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (if ,v (let [,binding ,v] ,then) ,...))))

(fn when-let [[binding value] ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (when ,v
         (let [,binding ,v] ,...)))))

(fn if-some [[binding value] then ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (if (not= ,v nil) (let [,binding ,v] ,then) ,...))))

(fn when-some [[binding value] ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (when (not= ,v nil)
         (let [,binding ,v] ,...)))))

(fn when-first [[binding coll] ...]
  (let [v (gensym :v)]
    `(let [,v (,(core-fn :first) ,coll)]
       (when (not= ,v nil)
         (let [,binding ,v] ,...)))))

(fn condp [pred expr ...]
  "(condp pred expr test result ... default): the result of the first test
  for which (pred test expr) holds."
  (let [v (gensym :v)
        clauses [...]
        forms []]
    (for [i 1 (- (length clauses) 1) 2]
      (table.insert forms `(,pred ,(. clauses i) ,v))
      (table.insert forms (. clauses (+ i 1))))
    (when (= 1 (% (length clauses) 2))
      (table.insert forms (. clauses (length clauses))))
    `(let [,v ,expr]
       (if ,(table.unpack forms)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Threading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn cond-threading [arrow x clauses]
  (let [v (gensym :v)
        bindings [v x]]
    (each [_ [test form] (ipairs (pairs-of clauses))]
      (table.insert bindings v)
      (table.insert bindings `(if ,test (,arrow ,v ,form) ,v)))
    `(let ,bindings ,v)))

(fn cond-> [x ...] (cond-threading (sym "->") x [...]))
(fn cond->> [x ...] (cond-threading (sym "->>") x [...]))

(fn as-> [expr name ...]
  (let [bindings [name expr]]
    (each [_ form (ipairs [...])]
      (table.insert bindings name)
      (table.insert bindings form))
    `(let ,bindings ,name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Loops
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn comprehension [bindings body]
  "Nested `each` loops for BINDINGS [x coll :let [...] :when test :while
  test y coll ...] around BODY."
  (let [steps (pairs-of bindings)]
    (fn build [i]
      (if (> i (length steps))
          body
          (let [[b v] (. steps i)]
            (if (keyword? b :let)
                `(let ,v
                   ,(build (+ i 1)))
                (keyword? b :when)
                `(when ,v
                   ,(build (+ i 1)))
                (keyword? b :while)
                `(when ,v
                   ,(build (+ i 1)))
                (let [defaults []
                      b (translate-binding b defaults)
                      inner (build (+ i 1))
                      inner (if (= (length defaults) 0) inner
                                `(let ,(let [bs []]
                                         (each [_ [k d] (ipairs defaults)]
                                           (table.insert bs k)
                                           (table.insert bs
                                                         `(if (= ,k nil) ,d ,k)))
                                         bs)
                                   ,inner))
                      ;; :while stops this loop at the first failing element.
                      while-test (let [[nb nv] (or (. steps (+ i 1)) [])]
                                   (when (keyword? nb :while) nv))]
                  (if while-test
                      `(each [_# ,b (ipairs (,(core-fn :items) ,v))
                              &until (not ,while-test)]
                         ,inner)
                      `(each [_# ,b (ipairs (,(core-fn :items) ,v))]
                         ,inner)))))))

    (build 1)))

(fn doseq [bindings ...]
  "(doseq [x coll :when test y other] body...): BODY for each combination,
  for side effects. A map's elements are its [k v] entries."
  (comprehension bindings `(do
                             ,...)))

(fn forv [bindings ...]
  "Clojure's `for` (eager, as a vector): (forv [x coll :when (odd? x)] (* x x))."
  (let [out (gensym :out)
        v (gensym :v)]
    `(let [,out []]
       ,(comprehension bindings
                       `(let [,v (do
                                   ,...)]
                          (when (not= ,v nil) (table.insert ,out ,v))))
       ,out)))

(fn loop [bindings ...]
  "(loop [a init b init] body), where (recur a b) in tail position loops
  again; Lua's proper tail calls keep the stack flat."
  (let [names (fcollect [i 1 (length bindings) 2] (. bindings i))
        inits (fcollect [i 2 (length bindings) 2] (. bindings i))]
    `((fn ,(sym :recur) ,names ,...) ,(table.unpack inits))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Collections
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn into [to from]
  "Clojure's into: a literal {} or [] TO says which it builds, as Lua can't
  tell an empty map from an empty vector."
  (if (sequence? to) `(,(core-fn :into-vec) ,to ,from)
      (and (table? to) (not (sym? to)) (not (list? to))) `(,(core-fn :into-map) ,to
                                                                                ,from)
      `(,(core-fn :into) ,to ,from)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exports
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

{: defmulti
 : defmethod
 : if-let
 : when-let
 : if-some
 : when-some
 : when-first
 : condp
 : cond->
 : cond->>
 : as->
 : doseq
 : forv
 : loop
 : into}
