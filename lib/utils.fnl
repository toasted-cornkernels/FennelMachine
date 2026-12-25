(require-macros :lib.clojure)
(ns lib.utils
  (:require [lib.core :refer [vec vals]]))

(defn global-filter
  "
  Filter that includes full-screen apps
  "
  []
  (let [filter (hs.window.filter.new)]
    (: filter :setAppFilter :Emacs {:allowRoles [:AXUnknown :AXStandardWindow :AXDialog :AXSystemDialog]})))

(defn desparsify
  "Remove gaps in a possibly sparse table."
  [in-table]
  (vec (vals in-table)))

{:global-filter global-filter
 :desparsify    desparsify}
