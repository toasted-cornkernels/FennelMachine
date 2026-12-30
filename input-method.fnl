"
Input methods: Cmd-Shift-J for Japanese, -K for Korean and -E for U.S., and a
source switched to on behalf of a holder, such as a minor mode for a site in a
language, and switched back once it lets go.

Selecting a source the usual way (TIS) changes the menu bar, but the focused
app often keeps typing with the old one, or composes Hangul half-way (ㅎㅏ),
until it is activated again. So bin/select-input-source.swift asks the app
itself to switch, as the Input menu does; where it can't, or the helper isn't
built, Hammerspoon is activated for a moment and the window focused back.
"

(require-macros :lib.clojure)
(local {: atom : deref : reset! : swap! : assoc : find-first : concat}
       (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))
(local swift (require :lib.swift))

(local log (hs.logger.new :input-method :info))

(local with-helper
       (swift.builder {:name :select-input-source
                       :unavailable #(log.i "selecting sources with TIS:" $1)}))

;; The running helper task, and the source a Cmd-Shift chord selects with TIS
;; once it is let go.
(local state (atom {:task nil :pending nil}))

(fn refocus []
  "Activate Hammerspoon and focus the frontmost window again, so that its app
  takes up the source just selected with TIS."
  (let [me hs.processInfo.processID
        app (hs.application.frontmostApplication)
        win (hs.window.focusedWindow)]
    (when (and app (not= (: app :pid) me))
      (: (hs.application.applicationForPID me) :activate)
      (if win (: win :focus) (: app :activate)))
    nil))

(fn on-reply [_ out]
  (doseq [line (str.split (str.trim out) "\n")]
         (when (= line :refocus) (refocus))
         (when (line:find :^unknown) (log.w line)))
  true)

(fn helper-task [path]
  "The running helper at PATH, started if need be."
  (let [{: task} (deref state)]
    (if (and task (task:isRunning)) task
        (let [task (hs.task.new path #(log.w "select-input-source exited" $1)
                                on-reply)]
          (task:start)
          (swap! state assoc :task task)
          task))))

(fn via-helper [id]
  "Ask the helper to select the source ID; whether it was built to ask."
  (let [asked (atom false)]
    (with-helper (fn [path]
                   (: (helper-task path) :setInput (.. id "\n"))
                   (reset! asked true))
      true)
    (deref asked)))

(fn via-tis [id]
  (hs.keycodes.currentSourceID id)
  (refocus))

(fn select-source [id]
  "Select the input source ID, e.g. com.apple.keylayout.US, so that the
  focused app types with it."
  (when (not (via-helper id)) (via-tis id))
  nil)

(fn source-id [pattern]
  "The ID of the first enabled input source matching the Lua PATTERN."
  (find-first #($1:find pattern)
              (concat (hs.keycodes.methods true) (hs.keycodes.layouts true))))

(fn bind-source [key pattern]
  "Bind Cmd-Shift-KEY to the source matching PATTERN. The helper is asked on
  the press, so the app has switched by the time the chord's keys go up; TIS
  and the refocus wait for the release, as activating mid-chord doesn't take."
  (hs.hotkey.bind [:cmd :shift] key
                  #(swap! state assoc :pending
                          (when-let [id (source-id pattern)]
                                    (when (not (via-helper id)) id)))
                  #(when-let [id (. (deref state) :pending)]
                             (swap! state assoc :pending nil) (via-tis id))))

(bind-source :j "[Hh]iragana")
(bind-source :k "Korean%.2Set")
(bind-source :e "keylayout%.US$")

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
      (select-source id))
    nil))

(fn release-source [holder]
  "Switch back to the source used before HOLDER's switch, if HOLDER is the
  latest holder and the source is still the one it switched to; one switched
  by hand meanwhile is left alone."
  (let [{: id : saved &as state} (deref held)]
    (when (= state.holder holder)
      (reset! held {})
      (when (and saved (= (hs.keycodes.currentSourceID) id))
        (select-source saved)))
    nil))

{: hold-source : release-source}
