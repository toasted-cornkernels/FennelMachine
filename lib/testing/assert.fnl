(fn eq? [actual expected message]
  (assert (= actual expected) (.. message " instead got " (hs.inspect actual))))

(fn not-eq? [first second message]
  (assert (not= first second)
          (.. message " instead both were " (hs.inspect first))))

(fn ok? [actual message]
  (assert (= (not (not actual)) true)
          (.. message " instead got " (hs.inspect actual))))

(fn table-eq? [actual expected message]
  "Whether two tables contain the same key/value pairs."
  (if (and (= (type actual) :table) (= (type expected) :table))
      (let [same-values? (fn [a b]
                           (accumulate [same true k v (pairs a)]
                             (and same (= v (. b k)))))]
        (assert (and (same-values? actual expected)
                     (same-values? expected actual))
                (.. message " expected " (hs.inspect expected) " instead got "
                    (hs.inspect actual))))
      (assert false (.. message " expected two tables but got " (type actual)
                        " and " (type expected)))))

{: eq? : not-eq? : ok? : table-eq?}
