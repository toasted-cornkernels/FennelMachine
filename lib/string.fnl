"
A subset of clojure.string. Patterns are Lua patterns where Clojure takes a
regex; `split` and `replace` take plain strings unless given :pattern true.
Required as `str`, the module is also callable as `clojure.core/str`.
"

(local {:str core-str} (require :lib.core))

(fn blank? [s]
  (or (= s nil) (= nil (string.find s "%S"))))

(fn trim [s] (string.match s "^%s*(.-)%s*$"))
(fn triml [s] (string.match s "^%s*(.*)$"))
(fn trimr [s] (string.match s "^(.-)%s*$"))
(fn trim-newline [s] (string.match s "^(.-)[\r\n]*$"))

(fn lower-case [s] (string.lower s))
(fn upper-case [s] (string.upper s))

(fn capitalize [s]
  (.. (string.upper (string.sub s 1 1)) (string.lower (string.sub s 2))))

(fn starts-with? [s prefix]
  (= (string.sub s 1 (length prefix)) prefix))

(fn ends-with? [s suffix]
  (or (= suffix "") (= (string.sub s (- (length suffix))) suffix)))

(fn includes? [s sub]
  (not= nil (string.find s sub 1 true)))

(fn index-of [s sub ?from]
  "The index, from 0, of SUB in S, or nil."
  (let [i (string.find s sub (+ (or ?from 0) 1) true)]
    (when i (- i 1))))

(fn join [sep ?coll]
  "(join coll) or (join sep coll), as strings."
  (let [[sep coll] (if (= ?coll nil) ["" sep] [sep ?coll])]
    (table.concat (icollect [_ x (ipairs (or coll []))]
                    (tostring x)) sep)))

(fn escape-pattern [s]
  (pick-values 1 (string.gsub s "[%^%$%(%)%%%.%[%]%*%+%-%?]" "%%%0")))

(fn split [s sep ?opts]
  "S split at each SEP, a plain string unless ?OPTS has :pattern true."
  (let [pattern (if (and ?opts ?opts.pattern) sep (escape-pattern sep))
        out []]
    (var start 1)
    (var done false)
    (while (not done)
      (let [(i j) (string.find s pattern start)]
        (if (and i (>= j i))
            (do
              (table.insert out (string.sub s start (- i 1)))
              (set start (+ j 1)))
            (do
              (table.insert out (string.sub s start))
              (set done true)))))
    out))

(fn split-lines [s]
  (split s "\r?\n" {:pattern true}))

(fn replace [s target replacement ?opts]
  "S with every TARGET, a plain string unless ?OPTS has :pattern true,
  replaced by REPLACEMENT, a string or a function of the match."
  (let [pattern (if (and ?opts ?opts.pattern) target (escape-pattern target))
        repl (if (= (type replacement) :string)
                 (if (and ?opts ?opts.pattern)
                     replacement
                     (pick-values 1 (string.gsub replacement "%%" "%%%%")))
                 replacement)]
    (pick-values 1 (string.gsub s pattern repl))))

(fn replace-first [s target replacement ?opts]
  (let [pattern (if (and ?opts ?opts.pattern) target (escape-pattern target))
        repl (if (and (= (type replacement) :string)
                      (not (and ?opts ?opts.pattern)))
                 (pick-values 1 (string.gsub replacement "%%" "%%%%"))
                 replacement)]
    (pick-values 1 (string.gsub s pattern repl 1))))

(fn reverse [s] (string.reverse s))

(fn re-find [pattern s]
  "The first match of Lua PATTERN in S: the whole match, or its captures as a
  vector [whole cap1 …] when it has captures."
  (let [res [(string.find s pattern)]]
    (when (. res 1)
      (if (> (length res) 2)
          [(string.sub s (. res 1) (. res 2)) (select 3 (table.unpack res))]
          (string.sub s (. res 1) (. res 2))))))

(fn re-seq [pattern s]
  (icollect [m (string.gmatch s pattern)] m))

(setmetatable {: blank?
               : trim
               : triml
               : trimr
               : trim-newline
               : lower-case
               : upper-case
               : capitalize
               : starts-with?
               : ends-with?
               : includes?
               : index-of
               : join
               : escape-pattern
               : split
               : split-lines
               : replace
               : replace-first
               : reverse
               : re-find
               : re-seq} {:__call (fn [_ ...] (core-str ...))})
