"
Clojure's syntax over Fennel: ns, def, defn (with arities and :keys
destructuring), declare, letfn, if-let and kin, cond, condp, cond->, some->,
as->, doseq, forv (Clojure's `for`), dotimes, loop/recur, defmulti/defmethod.

    (require-macros :lib.clojure)
    (ns my.module
      (:require [lib.core :refer [map filter assoc]]
                [lib.string :as str]))

Fennel's own forms stay as they are: let, fn, if, when, do, doto, ->, ->>,
partial, case (Fennel's pattern matching), comment.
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

(fn last-segment [s]
  (or (string.match s "([^%.]+)$") s))

(fn keyword? [x v]
  (and (= (type x) :string) (or (= v nil) (= x v))))

(fn pairs-of [seq]
  (fcollect [i 1 (length seq) 2] [(. seq i) (. seq (+ i 1))]))

;; Names `declare`d per scope, so `def`/`defn` set them instead of shadowing.
(local declared (setmetatable {} {:__mode :k}))

(fn declared? [name]
  (var scope (get-scope))
  (var found false)
  (while (and scope (not found))
    (when (?. declared scope (tostring name))
      (set found true))
    (set scope scope.parent))
  found)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Namespaces
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn require-spec [spec]
  "[binding value] pairs for one :require SPEC: a module symbol, or
  [module :as alias :refer [names]]."
  (if (sym? spec)
      [[(sym (last-segment (tostring spec))) `(require ,(tostring spec))]]
      (let [path (tostring (. spec 1))
            opts (collect [_ [k v] (ipairs (pairs-of (fcollect [i 2 (length spec)] (. spec i))))]
                   k v)
            out []]
        (when opts.as
          (table.insert out [opts.as `(require ,path)]))
        (when opts.refer
          (table.insert out [(collect [_ name (ipairs opts.refer)] (tostring name) name)
                             `(require ,path)]))
        (when (and (not opts.as) (not opts.refer))
          (table.insert out [(sym (last-segment path)) `(require ,path)]))
        out)))

(fn ns [name ...]
  "Declare the module NAME and its dependencies, as one `local`:

    (ns name \"doc\"
      (:require [lib.core :refer [map filter]]
                [lib.string :as str]
                lib.atom))"
  (let [bindings []]
    (each [_ clause (ipairs [...])]
      (when (list? clause)
        (let [kind (tostring (. clause 1))]
          (assert-compile (= kind :require) (.. "ns: unknown clause " kind) clause)
          (for [i 2 (length clause)]
            (each [_ b (ipairs (require-spec (. clause i)))]
              (table.insert bindings b))))))
    (if (= (length bindings) 0)
        nil
        (= (length bindings) 1)
        `(local ,(. bindings 1 1) ,(. bindings 1 2))
        `(local ,(list (table.unpack (icollect [_ [b] (ipairs bindings)] b)))
                (values ,(table.unpack (icollect [_ [_ v] (ipairs bindings)] v)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Definitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn declare [...]
  "Forward-declare names that a later def or defn defines."
  (let [scope (get-scope)
        names [...]]
    (when (= nil (. declared scope)) (tset declared scope {}))
    (each [_ n (ipairs names)]
      (tset (. declared scope) (tostring n) true))
    (if (= (length names) 1)
        `(var ,(. names 1) nil)
        `(var ,(list (table.unpack names)) nil))))

(fn def [name ...]
  "(def name value) or (def name \"doc\" value)."
  (let [n (select :# ...)
        value (select n ...)]
    (if (declared? name)
        `(set ,name ,value)
        `(local ,name ,value))))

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

(fn fn-body [args body]
  "ARGS translated, and BODY under the :or defaults."
  (let [defaults []
        args (translate-binding args defaults)]
    (if (= (length defaults) 0)
        (values args body)
        (let [bindings []]
          (each [_ [k v] (ipairs defaults)]
            (table.insert bindings k)
            (table.insert bindings `(if (= ,k nil) ,v ,k)))
          (values args [`(let ,bindings ,(table.unpack body))])))))

(fn arity-fn [arity]
  "(fn ...) for one arity, ([args] body...)."
  (let [(args body) (fn-body (. arity 1) (fcollect [i 2 (length arity)] (. arity i)))]
    `(fn ,args ,(table.unpack body))))

(fn make-fn [?name args ?doc body]
  "(fn ?name args ?doc body...)."
  (let [f (list (sym :fn))]
    (when ?name (table.insert f ?name))
    (table.insert f args)
    (when ?doc (table.insert f ?doc))
    (each [_ form (ipairs body)] (table.insert f form))
    f))

(fn multi-arity [?name ?doc arities]
  "A function dispatching on its argument count to ARITIES."
  (let [n (gensym :n)
        dispatch (list (sym :if))]
    (var variadic nil)
    (each [_ arity (ipairs arities)]
      (if (accumulate [found false _ a (ipairs (. arity 1))]
            (or found (= (tostring a) :&)))
          (set variadic arity)
          (do (table.insert dispatch `(= ,n ,(length (. arity 1))))
              (table.insert dispatch `(,(arity-fn arity) ...)))))
    (table.insert dispatch
                  (if variadic
                      `(,(arity-fn variadic) ...)
                      `(error (.. ,(tostring ?name) ": wrong number of args (" ,n ")"))))
    (make-fn ?name `[...] ?doc [`(let [,n (select :# ...)] ,dispatch)])))

(fn defn [name ...]
  "(defn name \"doc\"? [args] body...) or (defn name \"doc\"? ([args] body...) ...).
  Args destructure as in Clojure, with {:keys [...] :or {...} :as name}."
  (let [parts [...]
        doc (when (= (type (. parts 1)) :string) (. parts 1))
        parts (if doc (fcollect [i 2 (length parts)] (. parts i)) parts)
        declared (declared? name)
        fname (when (not declared) name)
        f (if (sequence? (. parts 1))
              (let [(args body) (fn-body (. parts 1) (fcollect [i 2 (length parts)] (. parts i)))]
                (make-fn fname args doc body))
              (multi-arity fname doc parts))]
    (if declared `(set ,name ,f) f)))

(fn defn- [...]
  "A private defn: the same, as only the exports table makes names public."
  (defn ...))

(fn defonce [name value]
  (def name value))

(fn letfn [fnspecs ...]
  "Mutually recursive local functions: (letfn [(f [x] ...) (g [y] ...)] body)."
  (let [names (icollect [_ spec (ipairs fnspecs)] (. spec 1))
        form (list (sym :do)
                   `(var ,(if (= (length names) 1) (. names 1) (list (table.unpack names))) nil))]
    (each [_ spec (ipairs fnspecs)]
      (let [(args body) (fn-body (. spec 2) (fcollect [i 3 (length spec)] (. spec i)))]
        (table.insert form `(set ,(. spec 1) ,(make-fn nil args nil body)))))
    (each [_ x (ipairs [...])] (table.insert form x))
    form))

(fn defmulti [name dispatch]
  "A function calling the method `defmethod` registered for (DISPATCH args),
  or for :default."
  `(local ,name
          (setmetatable
           {:methods {}}
           {:__call (fn [self# ...]
                      (let [v# (,dispatch ...)
                            m# (or (. self#.methods v#) (. self#.methods :default))]
                        (if m#
                            (m# ...)
                            (error (.. ,(tostring name) ": no method for "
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
       (when ,v (let [,binding ,v] ,...)))))

(fn if-some [[binding value] then ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (if (not= ,v nil) (let [,binding ,v] ,then) ,...))))

(fn when-some [[binding value] ...]
  (let [v (gensym :v)]
    `(let [,v ,value]
       (when (not= ,v nil) (let [,binding ,v] ,...)))))

(fn when-first [[binding coll] ...]
  (let [v (gensym :v)]
    `(let [,v (,(core-fn :first) ,coll)]
       (when (not= ,v nil) (let [,binding ,v] ,...)))))

(fn if-not [test then ...]
  `(if (not ,test) ,then ,...))

(fn when-not [test ...]
  `(when (not ,test) ,...))

(fn cond [...]
  "(cond test expr ... :else expr)."
  (let [clauses [...]
        n (length clauses)]
    (when (and (>= n 2) (keyword? (. clauses (- n 1)) :else))
      (tset clauses (- n 1) true))
    `(if ,(table.unpack clauses))))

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
    `(let [,v ,expr] (if ,(table.unpack forms)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Threading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn some-> [x ...] `(-?> ,x ,...))
(fn some->> [x ...] `(-?>> ,x ,...))

(fn cond-threading [arrow x clauses]
  (let [v (gensym :v)
        bindings [v x]]
    (each [_ [test form] (ipairs (pairs-of clauses))]
      (table.insert bindings v)
      (table.insert bindings `(if ,test (,arrow ,v ,form) ,v)))
    `(let ,bindings ,v)))

(fn cond-> [x ...] (cond-threading (sym :->) x [...]))
(fn cond->> [x ...] (cond-threading (sym :->>) x [...]))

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
            (if (keyword? b :let) `(let ,v ,(build (+ i 1)))
                (keyword? b :when) `(when ,v ,(build (+ i 1)))
                (keyword? b :while) `(when ,v ,(build (+ i 1)))
                (let [defaults []
                      b (translate-binding b defaults)
                      inner (build (+ i 1))
                      inner (if (= (length defaults) 0) inner
                                `(let ,(let [bs []]
                                         (each [_ [k d] (ipairs defaults)]
                                           (table.insert bs k)
                                           (table.insert bs `(if (= ,k nil) ,d ,k)))
                                         bs)
                                   ,inner))
                      ;; :while stops this loop at the first failing element.
                      while-test (let [[nb nv] (or (. steps (+ i 1)) [])]
                                   (when (keyword? nb :while) nv))]
                  (if while-test
                      `(each [_# ,b (ipairs (,(core-fn :items) ,v)) &until (not ,while-test)]
                         ,inner)
                      `(each [_# ,b (ipairs (,(core-fn :items) ,v))]
                         ,inner)))))))
    (build 1)))

(fn doseq [bindings ...]
  "(doseq [x coll :when test y other] body...): BODY for each combination,
  for side effects. A map's elements are its [k v] entries."
  (comprehension bindings `(do ,...)))

(fn forv [bindings ...]
  "Clojure's `for` (eager, as a vector): (forv [x coll :when (odd? x)] (* x x))."
  (let [out (gensym :out)
        v (gensym :v)]
    `(let [,out []]
       ,(comprehension bindings
                       `(let [,v (do ,...)]
                          (when (not= ,v nil) (table.insert ,out ,v))))
       ,out)))

(fn dotimes [[i n] ...]
  `(for [,i 0 (- ,n 1)] ,...))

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
      (and (table? to) (not (sym? to)) (not (list? to))) `(,(core-fn :into-map) ,to ,from)
      `(,(core-fn :into) ,to ,from)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exports
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

{: ns : declare : def : defn : defn- : defonce : letfn : defmulti : defmethod
 : if-let : when-let : if-some : when-some : when-first : if-not : when-not
 : cond : condp : some-> : some->> : cond-> : cond->> : as->
 : doseq : forv : dotimes : loop : into}
