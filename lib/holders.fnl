"
Something held on behalf of named holders, such as the VPN or Do Not Disturb:
acquired when the first holder arrives, and let go once none has remained for
a grace period, so a brief switch away doesn't undo it.
"

(require-macros :lib.clojure)
(local {: atom : deref : swap! : assoc : dissoc : update : empty? : keys}
       (require :lib.core))

(fn new [{: acquire : release : linger}]
  "A resource held by name. ACQUIRE is called with the first holder's name
  when it arrives, RELEASE once no holder has remained for LINGER seconds; a
  holder arriving within those seconds keeps it without acquiring it again.
  Returns {:hold :release :holders :held}: (hold name ?value) and
  (release name) for the holders, `holders` for their names and `held` for
  the map of names to the values they gave."
  (let [state (atom {:holders {} :timer nil :acquired? false})]
    (fn cancel []
      (when-let [timer (. (deref state) :timer)] (: timer :stop)
                (swap! state assoc :timer nil)))

    (fn hold [holder ?value]
      (cancel)
      (swap! state update :holders assoc holder (or ?value true))
      (when (not (. (deref state) :acquired?))
        (swap! state assoc :acquired? true)
        (acquire holder))
      nil)

    (fn let-go [holder]
      (swap! state update :holders dissoc holder)
      (when (and (empty? (. (deref state) :holders))
                 (not (. (deref state) :timer)))
        (swap! state assoc :timer
               (hs.timer.doAfter linger
                                 (fn []
                                   (swap! state assoc :timer nil)
                                   (when (empty? (. (deref state) :holders))
                                     (swap! state assoc :acquired? false)
                                     (release))))))
      nil)

    {: hold
     :release let-go
     :holders #(or (keys (. (deref state) :holders)) [])
     :held #(. (deref state) :holders)}))

{: new}
