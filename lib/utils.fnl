(local {: vec : vals} (require :lib.core))

(fn global-filter []
  "
  Filter that includes full-screen apps
  "
  (let [filter (hs.window.filter.new)]
    (: filter :setAppFilter :Emacs {:allowRoles [:AXUnknown :AXStandardWindow :AXDialog :AXSystemDialog]})))

(fn desparsify [in-table]
  "Remove gaps in a possibly sparse table."
  (vec (vals in-table)))

{:global-filter global-filter
 :desparsify    desparsify}
