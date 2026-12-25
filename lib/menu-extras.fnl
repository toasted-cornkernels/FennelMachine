"
macOS's own menu bar items (menu extras) such as the clock, Control Center,
Now Playing and Focus, by their AXIdentifier (com.apple.menuextra.*).

Control Center owned them up to macOS 26; from macOS 27 MenuBarAgent does, and
each sits inside a group (an AXHostingView) rather than directly in the bar.
"

(local owners [:com.apple.MenuBarAgent :com.apple.controlcenter])

(fn ax [element attribute]
  (let [(ok value) (pcall #(: element :attributeValue attribute))]
    (when ok value)))

(fn find-below [element id depth]
  (accumulate [found nil _ child (ipairs (or (ax element :AXChildren) []))
               &until found]
    (if (= (ax child :AXIdentifier) id) child
        (< depth 3) (find-below child id (+ depth 1)))))

(fn find [id]
  "The menu extra with identifier ID, or nil when it isn't in the menu bar."
  (accumulate [found nil _ bundle-id (ipairs owners) &until found]
    (let [app (hs.application.get bundle-id)
          bar (and app (ax (hs.axuielement.applicationElement app) :AXExtrasMenuBar))]
      (when bar (find-below bar id 0)))))

(fn readable? []
  "Whether a menu extras bar can be read at all, so a missing item means it
  isn't shown rather than that macOS hid them from us."
  (accumulate [ok false _ bundle-id (ipairs owners) &until ok]
    (let [app (hs.application.get bundle-id)]
      (not= nil (and app (ax (hs.axuielement.applicationElement app) :AXExtrasMenuBar))))))

{: find : readable?}
