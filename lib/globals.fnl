(require-macros :lib.clojure)
(ns lib.globals
  (:require [fennel]))

(global pprint
        (fn pprint
          [...]
          "
          Similar to print but formats table arguments for human readability
          "
          (let [n (select :# ...)]
            (print
             (table.unpack
              (fcollect [i 1 n]
                (let [x (select i ...)]
                  (match (type x)
                    "table" (fennel.view x)
                    _       x)))
              1 n)))))
