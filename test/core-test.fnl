(require-macros :lib.clojure)
(local is (require :lib.testing.assert))
(local c (require :lib.core))
(local str (require :lib.string))

(fn same? [a b]
  (= (hs.inspect a) (hs.inspect b)))

(defmulti area (fn [shape] shape.kind))
(defmethod area
  :square
  [{: side}]
  (* side side))

(defmethod area
  :default
  [_]
  0)

(describe :Core
          (fn []
            (it "maps, filters and reduces"
                (fn []
                  (is.ok? (same? (c.map c.inc [1 2 3]) [2 3 4]) :map)
                  (is.ok? (same? (c.map #(+ $1 $2) [1 2 3] [10 20]) [11 22])
                          "map two colls")
                  (is.ok? (same? (c.filter c.odd? [1 2 3 4 5]) [1 3 5]) :filter)
                  (is.ok? (same? (c.remove c.odd? [1 2 3 4 5]) [2 4]) :remove)
                  (is.ok? (same? (c.keep #(when (> $1 1) (* $1 10)) [1 2 3])
                                 [20 30]) :keep)
                  (is.eq? (c.reduce #(+ $1 $2) [1 2 3 4]) 10 :reduce)
                  (is.eq? (c.reduce #(+ $1 $2) 10 [1 2 3 4]) 20 "reduce init")
                  (is.eq? (c.reduce #(+ (or $1 0) (or $2 0)) []) 0
                          "reduce empty calls (f)")
                  (is.ok? (same? (c.mapcat (fn [x] [x x]) [1 2]) [1 1 2 2])
                          :mapcat)
                  (is.ok? (same? (c.map-indexed (fn [i x] [i x]) [:a :b])
                                 [[0 :a] [1 :b]])
                          :map-indexed)))
            (it "slices sequences"
                (fn []
                  (is.ok? (same? (c.take 2 [1 2 3]) [1 2]) :take)
                  (is.ok? (same? (c.drop 2 [1 2 3]) [3]) :drop)
                  (is.ok? (same? (c.take-while c.odd? [1 3 4 5]) [1 3])
                          :take-while)
                  (is.ok? (same? (c.drop-while c.odd? [1 3 4 5]) [4 5])
                          :drop-while)
                  (is.ok? (same? (c.drop-while c.odd? [1 3]) [])
                          "drop-while all")
                  (is.ok? (same? (c.rest [1 2 3]) [2 3]) :rest)
                  (is.eq? (c.next [1]) nil "next of one")
                  (is.ok? (same? (c.butlast [1 2 3]) [1 2]) :butlast)
                  (is.eq? (c.last [1 2 3]) 3 :last)
                  (is.eq? (c.nth [:a :b] 1) :b "nth from 0")
                  (is.ok? (same? (c.subvec [1 2 3 4] 1 3) [2 3]) :subvec)
                  (is.ok? (same? (c.range 3) [0 1 2]) :range)
                  (is.ok? (same? (c.range 5 0 -2) [5 3 1]) "range down")
                  (is.ok? (same? (c.partition 2 [1 2 3 4 5]) [[1 2] [3 4]])
                          :partition)
                  (is.ok? (same? (c.partition-all 2 [1 2 3]) [[1 2] [3]])
                          :partition-all)
                  (is.ok? (same? (c.partition-by c.odd? [1 3 2 4 5])
                                 [[1 3] [2 4] [5]])
                          :partition-by)))
            (it "searches and sorts"
                (fn []
                  (is.eq? (c.some #(when (> $1 1) $1) [1 2 3]) 2 :some)
                  (is.eq? (c.some c.odd? [2 4]) nil "some none")
                  (is.eq? (c.every? c.odd? [1 3]) true :every?)
                  (is.eq? (c.find-first c.even? [1 2 4]) 2 :find-first)
                  (is.ok? (same? (c.distinct [1 2 1 3 2]) [1 2 3]) :distinct)
                  (is.ok? (same? (c.sort [3 1 2]) [1 2 3]) :sort)
                  (is.ok? (same? (c.sort-by #(. $1 :n)
                                            [{:n 2 :k :a} {:n 1} {:n 2 :k :b}])
                                 [{:n 1} {:n 2 :k :a} {:n 2 :k :b}])
                          "sort-by is stable")
                  (is.ok? (same? (c.sort-by c.identity #(c.compare $2 $1)
                                            [1 3 2])
                                 [3 2 1])
                          "sort-by comparator")
                  (is.ok? (same? (c.frequencies [:a :b :a]) {:a 2 :b 1})
                          :frequencies)
                  (is.ok? (same? (c.group-by c.odd? [1 2 3])
                                 {true [1 3] false [2]})
                          :group-by)))
            (it "updates maps without changing them"
                (fn []
                  (let [m {:a 1}]
                    (is.ok? (same? (c.assoc m :b 2) {:a 1 :b 2}) :assoc)
                    (is.ok? (same? m {:a 1}) "assoc leaves m")
                    (is.ok? (same? (c.dissoc {:a 1 :b 2} :a) {:b 2}) :dissoc)
                    (is.ok? (same? (c.update m :a c.inc) {:a 2}) :update)
                    (is.ok? (same? (c.assoc-in {} [:a :b] 1) {:a {:b 1}})
                            :assoc-in)
                    (is.ok? (same? (c.update-in {:a {:b 1}} [:a :b] #(+ $1 $2)
                                                10)
                                   {:a {:b 11}})
                            :update-in)
                    (is.eq? (c.get-in {:a {:b 1}} [:a :b]) 1 :get-in)
                    (is.eq? (c.get-in {:a 1} [:a :b] :none) :none
                            "get-in not found")
                    (is.ok? (same? (c.merge {:a 1} nil {:b 2}) {:a 1 :b 2})
                            :merge)
                    (is.table-eq? (c.merge {:a 2 :c 3} {:a 1 :b 2})
                                  {:a 1 :b 2 :c 3} :merge-overwrites)
                    (is.ok? (same? (c.merge-with #(+ $1 $2) {:a 1} {:a 2})
                                   {:a 3})
                            :merge-with)
                    (is.ok? (same? (c.select-keys {:a 1 :b 2} [:a]) {:a 1})
                            :select-keys)
                    (is.ok? (same? (c.zipmap [:a :b] [1 2]) {:a 1 :b 2})
                            :zipmap)
                    (is.ok? (same? (into {} [[:a 1]]) {:a 1}) "into map")
                    (is.ok? (same? (into [1] [2 3]) [1 2 3]) "into vector")
                    (is.ok? (same? (into [] {}) []) "into empty vector")
                    (is.ok? (same? (c.into {:b 2} [[:a 1]]) {:a 1 :b 2})
                            "into map at runtime")
                    (is.ok? (same? (c.conj [1] 2 3) [1 2 3]) :conj)
                    (is.eq? (c.contains? {:a false} :a) true
                            "contains? false value")
                    (is.eq? (c.includes? [:a :b] :b) true :includes?)
                    (is.eq? (c.count {:a 1 :b 2}) 2 "count map")
                    (is.eq? (c.empty? {}) true :empty?)
                    (is.ok? (same? (c.seq {:a 1}) [[:a 1]]) "seq of map"))))
            (it "composes functions"
                (fn []
                  (is.eq? ((c.comp c.inc #(* 2 $1)) 3) 7 :comp)
                  (is.eq? ((c.complement c.odd?) 2) true :complement)
                  (is.ok? (same? ((c.juxt c.inc c.dec) 1) [2 0]) :juxt)
                  (is.eq? (c.apply #(+ $1 $2 $3) 1 [2 3]) 6 :apply)
                  (is.eq? ((c.fnil c.inc 0) nil) 1 :fnil)
                  (is.eq? (c.str :a nil 1) :a1 :str)))
            (it "keeps atoms"
                (fn []
                  (let [a (c.atom {:n 1})
                        seen []]
                    (c.add-watch a :w
                                 (fn [new old]
                                   (table.insert seen [new.n old.n])))
                    (c.swap! a c.update :n c.inc)
                    (is.eq? (. (c.deref a) :n) 2 :swap!)
                    (c.reset! a {:n 5})
                    (is.ok? (same? seen [[2 1] [5 2]]) :watchers))))))

(describe :String
          (fn []
            (it "splits, joins and trims"
                (fn []
                  (is.ok? (same? (str.split "a,b,,c" ",") [:a :b "" :c]) :split)
                  (is.ok? (same? (str.split :a.b ".") [:a :b]) "split is plain")
                  (is.ok? (same? (str.split "a  b" "%s+" {:pattern true})
                                 [:a :b])
                          "split pattern")
                  (is.eq? (str.join ", " [1 2]) "1, 2" :join)
                  (is.eq? (str.join [1 2]) :12 "join without separator")
                  (is.eq? (str.trim "  a b ") "a b" :trim)
                  (is.eq? (str.blank? " \n") true :blank?)
                  (is.eq? (str.starts-with? :hammer :ham) true :starts-with?)
                  (is.eq? (str.ends-with? :hammer :mer) true :ends-with?)
                  (is.eq? (str.includes? :a.b ".") true "includes? plain")
                  (is.eq? (str.replace :a.b.c "." "%") "a%b%c" "replace plain")
                  (is.eq? (str :x 1) :x1 "callable as str")))))

(describe :Macros
          (fn []
            (it "dispatches on defmulti"
                (fn []
                  (is.eq? (area {:kind :square :side 3}) 9 :defmethod)
                  (is.eq? (area {:kind :circle}) 0 "defmethod default")))
            (it :branches
                (fn []
                  (is.eq? (if-let [x 1] (+ x 1) :no) 2 :if-let)
                  (is.eq? (if-let [x false] x :no) :no "if-let else")
                  (is.eq? (if-some [x false] x :no) false "if-some keeps false")
                  (is.eq? (when-let [{: a} {:a 3}] a) 3 "when-let destructures")
                  (is.eq? (condp #(= $1 $2) 2 1 :one 2 :two :other) :two :condp)
                  (is.eq? (condp #(= $1 $2) 9 1 :one :other) :other
                          "condp default")
                  (is.eq? (cond-> 1 true c.inc false (* 10) true (* 2)) 4
                          :cond->)
                  (is.eq? (as-> 1 x (+ x 1) (* x 3)) 6 :as->)))
            (it :loops
                (fn []
                  (let [seen []]
                    (doseq [x [1 2 3] :when (c.odd? x) y [:a :b]]
                           (table.insert seen (.. x y)))
                    (is.ok? (same? seen [:1a :1b :3a :3b]) :doseq))
                  (let [seen []]
                    (doseq [{:keys [a] :or {a 0}} [{:a 1} {}]]
                           (table.insert seen a))
                    (is.ok? (same? seen [1 0]) "doseq :keys :or"))
                  (is.ok? (same? (forv [x
                                        [1 2 3 4]
                                        :let
                                        [y (* x x)]
                                        :when
                                        (c.even? x)]
                                       y)
                                 [4 16]) :forv)
                  (is.ok? (same? (forv [x [1 2 3 1] :while (< x 3)] x) [1 2])
                          "forv :while")
                  (is.ok? (same? (c.sort (forv [[k v] {:a 1 :b 2}] (.. k v)))
                                 [:a1 :b2])
                          "forv over map")
                  (is.eq? (loop [i 0 acc 0]
                                (if (< i 100000) (recur (+ i 1) (+ acc i)) acc))
                          4999950000 "loop/recur keeps the stack flat")))))
