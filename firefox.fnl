"
Firefox commands for firefox-mode, beyond those it inherits from browser-mode.
Firefox has no menu item for Reader View, so its shortcut is sent instead.
"

(local {: key-stroke} (require :lib.modes))

(local commands
       {:firefox.view.reader {:title "Toggle Reader View"
                              :fn (key-stroke [:cmd :alt] :r)}
        :firefox.window.new-private {:title "New private window"
                                     :fn (key-stroke [:cmd :shift] :p)}
        :firefox.history.show {:title "Show all history"
                               :fn (key-stroke [:cmd :shift] :h)}})

{: commands}
