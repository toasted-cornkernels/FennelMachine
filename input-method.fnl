"
Input methods: Cmd-Shift-J for Japanese, -K for Korean and -E for U.S., and a
source switched to on behalf of a holder, such as a minor mode for a site in a
language, and switched back once it lets go.
"

(require-macros :lib.clojure)
(local {: atom : deref : reset!} (require :lib.core))
(local minibuffer (require :lib.minibuffer))

(local refocus-timer (atom nil))

(fn refocus []
  "Activate Hammerspoon and focus the frontmost window again, so its app takes
  up the input source just selected: an app keeps typing with the old one, or
  composes half-way, until it is activated again."
  (let [me hs.processInfo.processID
        app (hs.application.frontmostApplication)
        win (hs.window.focusedWindow)]
    (when (and app (not= (: app :pid) me))
      (: (hs.application.applicationForPID me) :activate)
      (reset! refocus-timer
              (hs.timer.doAfter 0.03 #(if win (: win :focus) (: app :activate)))))
    nil))

(fn switch [select]
  "Select an input source with SELECT, a function, and have the focused app
  take it up."
  (select)
  (refocus)
  nil)

;; The app takes up the new source only once the chord is let go.
(hs.hotkey.bind [:cmd :shift] :j #(hs.keycodes.setMethod "ひらがな")
                refocus)

(hs.hotkey.bind [:cmd :shift] :k #(hs.keycodes.setMethod "2-Set Korean")
                refocus)

(hs.hotkey.bind [:cmd :shift] :e #(hs.keycodes.setLayout :U.S.) refocus)

;; Switching while the minibuffer reads keeps it reading, in the new language.
(doseq [chord [:s-J :s-K :s-E]] (minibuffer.pass-through chord))

;; The holder that switched the source, the source it switched to, and the one
;; it switched from; one holder at a time, the latest.
(local held (atom {:holder nil :id nil :saved nil}))

(fn hold-source [holder id]
  "Switch to the input source ID, e.g. com.apple.keylayout.US, on behalf of
  HOLDER, remembering the source to switch back to unless another holder's
  switch already did."
  (let [{: saved} (deref held)
        current (hs.keycodes.currentSourceID)]
    (reset! held {: holder : id :saved (or saved current)})
    (when (not= current id)
      (switch #(hs.keycodes.currentSourceID id)))
    nil))

(fn release-source [holder]
  "Switch back to the source used before HOLDER's switch, if HOLDER is the
  latest holder and the source is still the one it switched to; one switched
  by hand meanwhile is left alone."
  (let [{: id : saved &as state} (deref held)]
    (when (= state.holder holder)
      (reset! held {})
      (when (and saved (= (hs.keycodes.currentSourceID) id))
        (switch #(hs.keycodes.currentSourceID saved))))
    nil))

{: hold-source : release-source}
