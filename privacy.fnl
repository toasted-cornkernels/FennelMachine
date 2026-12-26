"
Clear what FennelMachine remembers of what you did: the histories that
commands recall from. `clear-history` picks one, or all of them, and asks
before clearing; `confirm-clear-all` clears all of them.

Bookmarks, saved layouts, named Spaces and voice corrections aren't here:
they are things you keep on purpose, and their own commands delete them.
"

(local {: assoc : map : keep : reduce : concat : count : empty?}
       (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(fn uses [module]
  "The count and clear functions of MODULE, required only when called."
  {:count #((. (require module) :history-count))
   :clear #((. (require module) :clear-history))})

(fn console-lines []
  (let [text (or (hs.console.getConsole) "")]
    (count (str.re-seq "[^\n]+" text))))

(local histories [{:name "Clipboard history"
                   :where "in memory"
                   :count #(length ((. (require :clipboard) :history)))
                   :clear #((. (require :clipboard) :clear))}
                  (assoc (uses :kmacro) :name "Keyboard macros" :where
                         "on disk")
                  (assoc (uses :shell) :name "Shell commands" :where "on disk")
                  (assoc (uses :eval) :name "Eval expressions" :where "on disk")
                  (assoc (uses :lib.minibuffer) :name "Minibuffer repeat"
                         :where "in memory")
                  (assoc (uses :launcher) :name "Launcher usage counts" :where
                         "on disk")
                  {:name "Hammerspoon console"
                   :where "in memory"
                   :unit :line
                   :count console-lines
                   :clear hs.console.clearConsole}
                  (assoc (uses :timeconvert) :name "Recent time zones" :where
                         "on disk")
                  (assoc (uses :spaces) :name "Recent Spaces" :where "on disk")
                  (assoc (uses :radio) :name "Last radio station" :where
                         "on disk")])

(fn count-of [h]
  (let [(ok n) (pcall h.count)]
    (if ok n 0)))

(fn clear [h]
  "Clear H, and the minibuffer's repeat state, which may show its entries."
  (minibuffer.clear-history)
  (let [(ok err) (pcall h.clear)]
    (when (not ok)
      (print (.. "privacy: couldn't clear " h.name ": " (tostring err))))
    ok))

(fn clear-all []
  "Clear every history."
  (let [failed (keep (fn [h]
                       (when (not (clear h)) h.name))
                     histories)]
    (minibuffer.message (if (empty? failed) "Cleared all history"
                            (.. "Couldn't clear " (str.join ", " failed))))))

(fn confirm-clear-all []
  "Clear every history after asking."
  (minibuffer.y-or-n-p "Clear all history?" clear-all))

(fn entries [n unit]
  (if (= unit :line) (.. n (if (= n 1) " line" " lines"))
      (= n 1) "1 entry"
      (.. n " entries")))

(fn clear-history []
  "Pick a history, or all of them, and clear it after asking."
  (let [total (reduce (fn [n h]
                        (if h.unit n (+ n (count-of h))))
                      0 histories)
        candidates (map (fn [h]
                          (let [n (count-of h)]
                            {:text h.name
                             :annotation (.. (if (= n 0) :empty
                                                 (entries n h.unit))
                                             "  " h.where)
                             :history h})) histories)]
    (minibuffer.completing-read "Clear history: "
                                (concat [{:text :Everything
                                          :annotation (.. (entries total)
                                                          " and the console")}]
                                        candidates)
                                {:no-repeat true
                                 :on-accept (fn [c]
                                              (if (not c) nil (not c.history)
                                                  (confirm-clear-all)
                                                  (minibuffer.y-or-n-p (.. "Clear "
                                                                           (c.text:lower)
                                                                           "?")
                                                                       #(when (clear c.history)
                                                                          (minibuffer.message (.. "Cleared "
                                                                                                  (c.text:lower)))))))})))

{: histories : clear-history : clear-all : confirm-clear-all}
