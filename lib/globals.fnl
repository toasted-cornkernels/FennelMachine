(require-macros :lib.clojure)
(ns lib.globals
  (:require [fennel]))

(global pprint
        (fn pprint
          [...]
          "
          Similar to print but formats table arguments for human readability
          "
          ;; Packed, not collected: arguments keep their places around nils.
          (let [args (table.pack ...)]
            (for [i 1 args.n]
              (when (= (type (. args i)) :table)
                (tset args i (fennel.view (. args i)))))
            (print (table.unpack args 1 args.n)))))
