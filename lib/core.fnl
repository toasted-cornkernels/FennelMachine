"
A subset of clojure.core over Lua tables, eager rather than lazy.

Vectors are sequential tables and maps are the rest; a map seqs to its [k v]
entries, a string to its characters, nil to nothing. Functions take the
collection last, like Clojure's sequence functions, and return new tables,
leaving their arguments alone; `transient`, `conj!`, `assoc!` and `persistent!`
build a table in place where copying would cost too much.
"

(local unpack (or table.unpack _G.unpack))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Predicates
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn nil? [x] (= x nil))
(fn some? [x] (not= x nil))
(fn true? [x] (= x true))
(fn false? [x] (= x false))
(fn string? [x] (= (type x) :string))
(fn number? [x] (= (type x) :number))
(fn boolean? [x] (= (type x) :boolean))
(fn table? [x] (= (type x) :table))
(fn fn? [x]
  (or (= (type x) :function)
      (and (= (type x) :table)
           (let [mt (getmetatable x)]
             (and (= (type mt) :table) (not= nil (rawget mt :__call)))))))

(fn int? [x]
  (and (number? x) (= x (math.floor x))))

(fn zero? [x] (= x 0))
(fn pos? [x] (> x 0))
(fn neg? [x] (< x 0))
(fn even? [x] (= 0 (% x 2)))
(fn odd? [x] (= 1 (% x 2)))

(fn vector? [x]
  "Whether X is a sequential table: empty, or indexed from 1."
  (and (table? x) (or (not= nil (rawget x 1)) (= nil (next x)))))

(fn map? [x]
  "Whether X is a table keyed by anything but 1, 2, …"
  (and (table? x) (= nil (rawget x 1)) (not= nil (next x))))

(fn coll? [x] (table? x))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn identity [x] x)

(fn constantly [x] (fn [] x))

(fn inc [x] (+ x 1))
(fn dec [x] (- x 1))

(fn complement [f]
  (fn [...] (not (f ...))))

(fn comp [...]
  "Compose functions right to left; (comp) is `identity`."
  (let [fs [...]
        n (select "#" ...)]
    (if (= n 0) identity (= n 1) (. fs 1)
        (fn [...]
          (var result [((. fs n) ...)])
          (for [i (- n 1) 1 -1]
            (set result [((. fs i) (unpack result))]))
          (unpack result)))))

;; `partial` is Fennel's own.

(fn apply [f ...]
  "Call F with the arguments, the last of which is a sequence spliced in."
  (let [n (select "#" ...)
        args [...]
        spliced (or (. args n) [])
        all []]
    (for [i 1 (- n 1)]
      (tset all i (. args i)))
    (each [i v (ipairs spliced)]
      (tset all (+ (- n 1) i) v))
    (f (unpack all 1 (+ (- n 1) (length spliced))))))

(fn juxt [...]
  (let [fs [...]]
    (fn [...]
      (icollect [_ f (ipairs fs)] (f ...)))))

(fn fnil [f default]
  (fn [x ...]
    (f (if (= x nil) default x) ...)))

(fn memoize [f]
  "Remember F's result for each first argument."
  (let [cache {}
        none {}]
    (fn [x]
      (let [k (if (= x nil) none x)
            hit (. cache k)]
        (if (not= hit nil) hit (let [v (f x)]
                                 (tset cache k v)
                                 v))))))

(fn every-pred [...]
  (let [ps [...]]
    (fn [x]
      (accumulate [ok true _ p (ipairs ps) &until (not ok)]
        (not (not (p x)))))))

(fn some-fn [...]
  (let [ps [...]]
    (fn [x]
      (accumulate [found nil _ p (ipairs ps) &until found]
        (p x)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sequences
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn chars [s]
  (icollect [c (string.gmatch s utf8.charpattern)] c))

(fn seq [coll]
  "COLL as a vector, or nil when empty: a vector as is, a map as its [k v]
  entries, a string as its characters."
  (if (= coll nil) nil
      (string? coll) (when (not= coll "") (chars coll))
      (= nil (next coll)) nil
      (not= nil (rawget coll 1)) coll
      (icollect [k v (pairs coll)] [k v])))

(fn items [coll]
  "COLL's elements as a vector, empty rather than nil."
  (or (seq coll) []))

(fn empty? [coll]
  (= nil (seq coll)))

(fn not-empty [coll]
  (when (not (empty? coll)) coll))

(fn count [coll]
  (if (= coll nil) 0
      (string? coll) (utf8.len coll)
      (vector? coll) (length coll)
      (accumulate [n 0 _ (pairs coll)] (+ n 1))))

(fn first [coll] (. (items coll) 1))
(fn second [coll] (. (items coll) 2))
(fn last [coll]
  (let [xs (items coll)] (. xs (length xs))))

(fn ffirst [coll] (first (first coll)))

(fn nth [coll i ?not-found]
  "Element I, from 0 as in Clojure."
  (let [v (. (items coll) (+ i 1))]
    (if (= v nil) ?not-found v)))

(fn subvec [v start ?end]
  "Elements START (inclusive) to ?END (exclusive) of V, from 0."
  (let [stop (or ?end (length v))]
    (fcollect [i (+ start 1) stop] (. v i))))

(fn rest [coll]
  (let [xs (items coll)]
    (fcollect [i 2 (length xs)] (. xs i))))

(fn next* [coll]
  (seq (rest coll)))

(fn butlast [coll]
  (let [xs (items coll)]
    (seq (fcollect [i 1 (- (length xs) 1)]
           (. xs i)))))

(fn take [n coll]
  (let [xs (items coll)]
    (fcollect [i 1 (math.min n (length xs))]
      (. xs i))))

(fn drop [n coll]
  (let [xs (items coll)]
    (fcollect [i (+ (math.max n 0) 1) (length xs)]
      (. xs i))))

(fn take-last [n coll]
  (let [xs (items coll)]
    (drop (- (length xs) n) xs)))

(fn drop-last [n coll]
  (let [xs (items coll)]
    (take (- (length xs) n) xs)))

(fn take-while [pred coll]
  (let [out []]
    (each [_ x (ipairs (items coll)) &until (not (pred x))]
      (table.insert out x))
    out))

(fn drop-while [pred coll]
  (let [xs (items coll)
        n (length xs)]
    (var i 1)
    (while (and (<= i n) (pred (. xs i)))
      (set i (+ i 1)))
    (fcollect [j i n] (. xs j))))

(fn range [a ?b ?step]
  "(range n) is 0 … n-1; (range a b) a … b-1; (range a b step)."
  (let [[start stop step] (if (= ?b nil) [0 a 1] [a ?b (or ?step 1)])
        out []]
    (if (> step 0)
        (do
          (var i start)
          (while (< i stop) (table.insert out i) (set i (+ i step))))
        (< step 0)
        (do
          (var i start)
          (while (> i stop) (table.insert out i) (set i (+ i step)))))
    out))

(fn repeat* [n x]
  (fcollect [_ 1 n] x))

(fn repeatedly [n f]
  (fcollect [_ 1 n] (f)))

(fn iterate [n f x]
  "The first N of X, (f X), (f (f X)), …"
  (var v x)
  (fcollect [i 1 n]
    (let [current v]
      (set v (f v))
      current)))

(fn reverse [coll]
  (let [xs (items coll)
        n (length xs)]
    (fcollect [i n 1 -1] (. xs i))))

(fn map [f ...]
  "Apply F to the elements of each collection in turn, as long as the
  shortest; F of a map's entries [k v]."
  (let [n (select "#" ...)]
    (if (= n 1)
        (icollect [_ x (ipairs (items ...))]
          (f x))
        (let [colls (icollect [_ c (ipairs [...])]
                      (items c))
              len (accumulate [m math.huge _ c (ipairs colls)]
                    (math.min m (length c)))]
          (fcollect [i 1 (if (= len math.huge) 0 len)]
            (f (unpack (icollect [_ c (ipairs colls)] (. c i)))))))))

(fn map-indexed [f coll]
  "F of each element's index, from 0, and the element."
  (icollect [i x (ipairs (items coll))]
    (f (- i 1) x)))

(fn keep [f coll]
  "The non-nil results of F on COLL."
  (icollect [_ x (ipairs (items coll))]
    (f x)))

(fn keep-indexed [f coll]
  (icollect [i x (ipairs (items coll))]
    (f (- i 1) x)))

(fn filter [pred coll]
  (icollect [_ x (ipairs (items coll))]
    (when (pred x) x)))

(fn remove [pred coll]
  (icollect [_ x (ipairs (items coll))]
    (when (not (pred x)) x)))

(fn reduce [f ...]
  "(reduce f coll) or (reduce f init coll)."
  (let [n (select "#" ...)]
    (if (= n 1)
        (let [xs (items ...)]
          (if (= (length xs) 0) (f)
              (accumulate [acc (. xs 1) i x (ipairs xs)]
                (if (= i 1) acc (f acc x)))))
        (let [(init coll) ...]
          (accumulate [acc init _ x (ipairs (items coll))]
            (f acc x))))))

(fn reduce-kv [f init m]
  "F of the accumulator, each key and its value. A vector's keys are its
  indices from 0, in order."
  (if (vector? m)
      (accumulate [acc init i v (ipairs m)] (f acc (- i 1) v))
      (accumulate [acc init k v (pairs (or m {}))]
        (f acc k v))))

(fn reductions [f init coll]
  (var acc init)
  (let [out [init]]
    (each [_ x (ipairs (items coll))]
      (set acc (f acc x))
      (table.insert out acc))
    out))

(fn concat [...]
  ;; Packed once: (select i ...) in the loop would make it quadratic.
  (let [colls (table.pack ...)
        out []]
    (for [i 1 colls.n]
      (each [_ x (ipairs (items (. colls i)))]
        (table.insert out x)))
    out))

(fn mapcat [f ...]
  (let [out []]
    (each [_ coll (ipairs (map f ...))]
      (each [_ x (ipairs (items coll))]
        (table.insert out x)))
    out))

(fn some [pred coll]
  "The first truthy (PRED x), or nil."
  (accumulate [found nil _ x (ipairs (items coll)) &until found]
    (let [v (pred x)] (if v v nil))))

(fn every? [pred coll]
  (accumulate [ok true _ x (ipairs (items coll)) &until (not ok)]
    (not (not (pred x)))))

(fn not-any? [pred coll] (not (some pred coll)))
(fn not-every? [pred coll] (not (every? pred coll)))

(fn find-first [pred coll]
  "The first element of COLL satisfying PRED."
  (accumulate [found nil _ x (ipairs (items coll)) &until (not= found nil)]
    (when (pred x) x)))

(fn index-of [pred coll]
  "The index, from 0, of the first element satisfying PRED, or nil."
  (accumulate [found nil i x (ipairs (items coll)) &until found]
    (when (pred x) (- i 1))))

(fn distinct [coll]
  (let [seen {}]
    (icollect [_ x (ipairs (items coll))]
      (when (not (. seen x))
        (tset seen x true)
        x))))

(fn dedupe [coll]
  "COLL without consecutive duplicates."
  (var prev {})
  (icollect [_ x (ipairs (items coll))]
    (when (not= x prev)
      (set prev x)
      x)))

(fn interpose [sep coll]
  (let [out []]
    (each [i x (ipairs (items coll))]
      (when (> i 1) (table.insert out sep))
      (table.insert out x))
    out))

(fn interleave [...]
  (let [colls (icollect [_ c (ipairs [...])]
                (items c))
        len (accumulate [m math.huge _ c (ipairs colls)]
              (math.min m (length c)))
        out []]
    (for [i 1 (if (= len math.huge) 0 len)]
      (each [_ c (ipairs colls)]
        (table.insert out (. c i))))
    out))

(fn partition [n ?step coll]
  "Groups of N, every ?STEP; a short last group is left out."
  (let [[step xs] (if (= coll nil) [n (items ?step)] [?step (items coll)])
        out []]
    (var i 1)
    (while (<= (+ i n -1) (length xs))
      (table.insert out (fcollect [j i (+ i n -1)] (. xs j)))
      (set i (+ i step)))
    out))

(fn partition-all [n coll]
  "Groups of N, the last perhaps shorter."
  (let [xs (items coll)]
    (fcollect [i 1 (length xs) n]
      (fcollect [j i (math.min (+ i n -1) (length xs))]
        (. xs j)))))

(fn partition-by [f coll]
  "Runs of COLL for which F returns the same value."
  (let [out []]
    (var run nil)
    (var key {})
    (each [_ x (ipairs (items coll))]
      (let [k (f x)]
        (if (and run (= k key))
            (table.insert run x)
            (do
              (set run [x])
              (set key k)
              (table.insert out run)))))
    out))

(fn split-at [n coll] [(take n coll) (drop n coll)])
(fn split-with [pred coll] [(take-while pred coll) (drop-while pred coll)])

(fn compare [a b]
  (if (= a b) 0
      (= a nil) -1
      (= b nil) 1
      (< a b) -1
      1))

(fn sort-by [keyfn ?cmp coll]
  "COLL sorted by (KEYFN x), with ?CMP returning a number as `compare` does;
  stable."
  (let [[cmp xs] (if (= coll nil) [compare ?cmp] [?cmp coll])
        decorated (map-indexed (fn [i x] [(keyfn x) i x]) xs)]
    (table.sort decorated
                (fn [[ka ia] [kb ib]]
                  (let [c (cmp ka kb)]
                    (if (= c 0) (< ia ib) (< c 0)))))
    (icollect [_ [_ _ x] (ipairs decorated)] x)))

(fn sort [?cmp coll]
  (if (= coll nil)
      (sort-by identity compare ?cmp)
      (sort-by identity ?cmp coll)))

(fn max-key [f ...]
  (accumulate [best nil _ x (ipairs [...])]
    (if (or (= best nil) (>= (f x) (f best))) x best)))

(fn min-key [f ...]
  (accumulate [best nil _ x (ipairs [...])]
    (if (or (= best nil) (<= (f x) (f best))) x best)))

(fn max [...] (math.max ...))
(fn min [...] (math.min ...))

(fn frequencies [coll]
  (accumulate [acc {} _ x (ipairs (items coll))]
    (doto acc
      (tset x (+ 1 (or (. acc x) 0))))))

(fn group-by [f coll]
  (accumulate [acc {} _ x (ipairs (items coll))]
    (let [k (f x)]
      (when (= nil (. acc k)) (tset acc k []))
      (table.insert (. acc k) x)
      acc)))

(fn index-by [f coll]
  "A map of (F x) to x."
  (collect [_ x (ipairs (items coll))]
    (f x)
    x))

(fn flatten [coll]
  (let [out []]
    (fn walk [xs]
      (each [_ x (ipairs xs)]
        (if (vector? x) (walk x) (table.insert out x))))

    (walk (items coll))
    out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Collections
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn copy [coll]
  "A shallow copy of COLL, keeping its metatable."
  (when coll
    (setmetatable (collect [k v (pairs coll)] k v) (getmetatable coll))))

(fn get [m k ?not-found]
  (let [v (when (not= m nil) (. m k))]
    (if (= v nil) ?not-found v)))

(fn get-in [m ks ?not-found]
  (let [v (accumulate [cur m _ k (ipairs ks) &until (= cur nil)]
            (when (table? cur) (. cur k)))]
    (if (= v nil) ?not-found v)))

(fn contains? [coll k]
  "Whether COLL has key K; a vector's keys are its indices from 0."
  (if (= coll nil) false
      (vector? coll) (and (int? k) (>= k 0) (< k (length coll)))
      (not= nil (. coll k))))

(fn includes? [coll x]
  "Whether vector COLL has element X (Clojure's (some #{x} coll))."
  (accumulate [found false _ y (ipairs (items coll)) &until found]
    (= x y)))

(fn keys [m]
  (when m
    (seq (icollect [k (pairs m)] k))))

(fn vals [m]
  (when m
    (seq (icollect [_ v (pairs m)] v))))

(fn assoc [m ...]
  (let [out (or (copy m) {})]
    (for [i 1 (select "#" ...) 2]
      (let [(k v) (select i ...)]
        (tset out k v)))
    out))

(fn dissoc [m ...]
  (let [out (or (copy m) {})]
    (for [i 1 (select "#" ...)]
      (tset out (select i ...) nil))
    out))

(fn update [m k f ...]
  (assoc m k (f (get m k) ...)))

(fn assoc-in [m [k & ks] v]
  (if (= (length ks) 0)
      (assoc m k v)
      (assoc m k (assoc-in (get m k) ks v))))

(fn update-in [m ks f ...]
  (assoc-in m ks (f (get-in m ks) ...)))

(fn select-keys [m ks]
  (collect [_ k (ipairs ks)] k (get m k)))

(fn merge [...]
  "Merge maps left to right; nil arguments are skipped."
  (let [out {}]
    (for [i 1 (select "#" ...)]
      (each [k v (pairs (or (select i ...) {}))]
        (tset out k v)))
    out))

(fn merge-with [f ...]
  (let [out {}]
    (for [i 1 (select "#" ...)]
      (each [k v (pairs (or (select i ...) {}))]
        (tset out k (if (= nil (. out k)) v (f (. out k) v)))))
    out))

(fn zipmap [ks vs]
  (let [ks (items ks)
        vs (items vs)]
    (collect [i k (ipairs ks) &until (> i (length vs))]
      k
      (. vs i))))

(fn update-vals [m f]
  (collect [k v (pairs (or m {}))]
    k
    (f v)))

(fn update-keys [m f]
  (collect [k v (pairs (or m {}))]
    (f k)
    v))

(fn filter-vals [pred m]
  (collect [k v (pairs (or m {}))]
    (when (pred v) (values k v))))

(fn filter-keys [pred m]
  (collect [k v (pairs (or m {}))]
    (when (pred k) (values k v))))

(fn conj [coll ...]
  "COLL with the values added: at the end of a vector, as [k v] entries into
  a map."
  (let [out (or (copy coll) [])]
    (for [i 1 (select "#" ...)]
      (let [x (select i ...)]
        (if (map? coll)
            (tset out (. x 1) (. x 2))
            (table.insert out x))))
    out))

(fn into-map [to from]
  "TO, a map, with FROM's [k v] entries added, as a copy."
  (let [out (or (copy to) {})]
    (each [_ [k v] (ipairs (items from))]
      (tset out k v))
    out))

(fn into-vec [to from]
  "TO, a vector, with FROM's elements added, as a copy."
  (let [out (or (copy to) [])]
    (each [_ x (ipairs (items from))]
      (table.insert out x))
    out))

(fn into [to from]
  "Add FROM's elements to a copy of TO: [k v] entries into a map, elements
  onto a vector. An empty TO is taken for a vector unless FROM is a map; the
  `into` macro of lib.clojure tells {} from [] where they are written."
  (if (or (map? to) (and (= nil (next (or to {}))) (map? from)))
      (into-map to from)
      (into-vec to from)))

(fn vec [coll]
  (icollect [_ x (ipairs (items coll))]
    x))

(fn set* [coll]
  "A map from each element to true."
  (collect [_ x (ipairs (items coll))]
    x
    true))

(fn peek [v] (. v (length v)))
(fn pop [v] (drop-last 1 v))

(fn empty [coll] (if (map? coll) {} []))

;; Transients: build a fresh table in place, as Clojure's do.
(fn transient [coll] (copy coll))
(fn persistent! [coll] coll)
(fn conj! [coll x] (doto coll (table.insert x)))
(fn assoc! [m k v] (doto m (tset k v)))
(fn dissoc! [m k] (doto m (tset k nil)))
(fn pop! [v] (doto v (table.remove)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Strings and values
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn str [...]
  "Concatenate the arguments' string forms; nil is \"\"."
  (table.concat (fcollect [i 1 (select "#" ...)]
                  (let [x (select i ...)]
                    (if (= x nil) "" (tostring x))))))

(fn subs [s start ?end]
  "Characters START (inclusive) to ?END (exclusive) of S, from 0, in bytes."
  (string.sub s (+ start 1) (or ?end -1)))

(fn name [x]
  (tostring x))

(fn boolean [x] (not (not x)))

(fn rand-nth [coll]
  (let [xs (items coll)]
    (. xs (math.random (length xs)))))

(fn clamp [lo hi x] (math.max lo (math.min hi x)))

(fn trampoline [f ...]
  (var v (f ...))
  (while (= (type v) :function) (set v (v)))
  v)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Atoms
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local atoms (require :lib.atom))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exports
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

{: nil?
 : some?
 : true?
 : false?
 : string?
 : number?
 : boolean?
 : table?
 : fn?
 : int?
 : zero?
 : pos?
 : neg?
 : even?
 : odd?
 : vector?
 : map?
 : coll?
 : identity
 : constantly
 : inc
 : dec
 : complement
 : comp
 : apply
 : juxt
 : fnil
 : memoize
 : every-pred
 : some-fn
 : seq
 : items
 : empty?
 : not-empty
 : count
 : first
 : second
 : last
 : ffirst
 : nth
 : subvec
 : rest
 :next next*
 : butlast
 : take
 : drop
 : take-last
 : drop-last
 : take-while
 : drop-while
 : range
 :repeat repeat*
 : repeatedly
 : iterate
 : reverse
 : map
 : map-indexed
 : keep
 : keep-indexed
 : filter
 : remove
 : reduce
 : reduce-kv
 : reductions
 : concat
 : mapcat
 : some
 : every?
 : not-any?
 : not-every?
 : find-first
 : index-of
 : distinct
 : dedupe
 : interpose
 : interleave
 : partition
 : partition-all
 : partition-by
 : split-at
 : split-with
 : compare
 : sort-by
 : sort
 : max-key
 : min-key
 : max
 : min
 : frequencies
 : group-by
 : index-by
 : flatten
 : copy
 : get
 : get-in
 : contains?
 : includes?
 : keys
 : vals
 : assoc
 : dissoc
 : update
 : assoc-in
 : update-in
 : select-keys
 : merge
 : merge-with
 : zipmap
 : update-vals
 : update-keys
 : filter-vals
 : filter-keys
 : conj
 : into
 : into-map
 : into-vec
 : vec
 :set set*
 : peek
 : pop
 : empty
 : transient
 : persistent!
 : conj!
 : assoc!
 : dissoc!
 : pop!
 : str
 : subs
 : name
 : boolean
 : rand-nth
 : clamp
 : trampoline
 :atom atoms.atom
 :deref atoms.deref
 :reset! atoms.reset!
 :swap! atoms.swap!
 :add-watch atoms.add-watch
 :remove-watch atoms.remove-watch}
