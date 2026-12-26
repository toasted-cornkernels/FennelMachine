"
Commands for browser-mode, the mode Safari and Firefox derive from. They send
the shortcuts browsers share by convention, so a browser's own mode only needs
to override what it does differently.
"

(local {: reduce : assoc!} (require :lib.core))
(local {: key-stroke} (require :lib.modes))

(local shortcuts
       [[:browser.focus-address "Focus address bar" [:cmd] :l]
        [:browser.find "Find in page" [:cmd] :f]
        [:browser.back :Back [:cmd] "["]
        [:browser.forward :Forward [:cmd] "]"]
        [:browser.tab.new "New tab" [:cmd] :t]
        [:browser.tab.close "Close tab" [:cmd] :w]
        [:browser.tab.previous "Previous tab" [:ctrl :shift] :tab]
        [:browser.tab.next "Next tab" [:ctrl] :tab]
        [:browser.tab.reopen "Reopen closed tab" [:cmd :shift] :t]
        [:browser.window.new "New window" [:cmd] :n]
        [:browser.zoom.in "Zoom in" [:cmd] "="]
        [:browser.zoom.out "Zoom out" [:cmd] "-"]
        [:browser.zoom.reset "Actual size" [:cmd] :0]
        [:browser.reload.page "Reload page" [:cmd] :r]
        [:browser.bookmark.add "Bookmark page" [:cmd] :d]])

(local commands (reduce (fn [cmds [id title mods key]]
                          (assoc! cmds id {: title :fn (key-stroke mods key)}))
                        {} shortcuts))

{: commands}
