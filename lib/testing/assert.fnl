(require-macros :lib.clojure)
(ns lib.testing.assert)

(defn eq?
  [actual expected message]
  (assert (= actual expected) (.. message " instead got " (hs.inspect actual))))

(defn not-eq?
  [first second message]
  (assert (not= first second) (.. message " instead both were " (hs.inspect first))))

(defn ok?
  [actual message]
  (assert (= (not (not actual)) true) (.. message " instead got " (hs.inspect actual))))

{: eq? : not-eq? : ok?}
