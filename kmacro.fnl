"
Keyboard macros, like Emacs' kmacro: record the keys you type, replay them,
name and keep them across reloads. `clear-history` forgets them all, since
a macro may hold whatever was typed while recording.

Recording stops from the leader menu, so the keys from the last leader chord
on (the stop command itself) are left out. A macro may still use the leader
in the middle: replayed keys run hotkeys like typed ones.
"

(require-macros :lib.clojure)
(local {: map
        : map-indexed
        : filter
        : keep
        : some
        : every?
        : includes?
        : sort
        : first
        : last
        : nth
        : take
        : count
        : assoc
        : dissoc
        : conj!
        : inc
        : dec
        : atom
        : deref
        : reset!} (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(local last-key :kmacro.last)
(local named-key :kmacro.named)
(local step-delay 0.004)

(local types hs.eventtap.event.types)
(local mod-names [:cmd :alt :ctrl :shift :fn])

;; {:tap :events :menubar} while recording.
(local recording (atom nil))
;; The replay timer, kept so it isn't garbage collected, and set while
;; playing so that a recording leaves the replayed keys out.
(local playing (atom nil))

(fn mods-of [flags]
  (filter #(. flags $1) mod-names))

(fn same-mods? [a b]
  (and (= (count a) (count b)) (every? #(includes? b $1) a)))

(fn leader-chords []
  "The keys that open a leader menu, as {:code :mods}."
  (let [(ok config) (pcall require :config)]
    (keep (fn [k]
            (when (and (= (type k.action) :string)
                       (k.action:match "^lib%.modal:"))
              {:code (. hs.keycodes.map k.key) :mods (or k.mods [])}))
          (or (and ok config.keys) []))))

(fn leader? [chords event]
  (some #(and (= $1.code event.c) (same-mods? $1.mods event.f)) chords))

(fn trim-leader [events]
  "EVENTS up to the last leader chord, which started the command that stopped
  the recording. The hotkey may show up twice in a row; both go."
  (let [chords (leader-chords)
        found (last (map-indexed (fn [i e]
                                   (when (and e.d (leader? chords e)) i))
                                 events))]
    (if (not found)
        events
        (take (loop [start found] (if (and (> start 0)
                                           (leader? chords
                                                    (nth events (dec start))))
                                      (recur (dec start))
                                      start)) events))))

(fn recording? [] (not= (deref recording) nil))

(fn start []
  "Start recording keys, like kmacro-start-macro."
  (if (deref recording)
      (minibuffer.message "Already defining a keyboard macro")
      (let [events []
            tap (hs.eventtap.new [types.keyDown types.keyUp]
                                 (fn [event]
                                   (when (not (deref playing))
                                     (conj! events
                                            {:d (= (event:getType)
                                                   types.keyDown)
                                             :c (event:getKeyCode)
                                             :f (mods-of (event:getFlags))}))
                                   false))
            menubar (hs.menubar.new)]
        (when menubar
          (menubar:setTitle "● Macro")
          (menubar:setTooltip "Defining a keyboard macro (s-SPC K ) stops)"))
        (reset! recording {: tap : events : menubar})
        (tap:start)
        (minibuffer.message "Defining keyboard macro..."))))

(fn key-downs [events]
  (count (filter #$1.d events)))

(fn stop []
  "Stop recording and keep the macro as the last one, like kmacro-end-macro."
  (if (not (deref recording))
      (minibuffer.message "Not defining a keyboard macro")
      (let [{: tap : events : menubar} (deref recording)
            events (trim-leader events)]
        (tap:stop)
        (when menubar (menubar:delete))
        (reset! recording nil)
        (if (= (key-downs events) 0)
            (minibuffer.message "Empty keyboard macro; the last one is kept")
            (do
              (hs.settings.set last-key events)
              (minibuffer.message (.. "Keyboard macro defined: "
                                      (key-downs events) " keys")))))))

(fn toggle []
  "Start recording, or stop when recording."
  (if (deref recording) (stop) (start)))

(fn play [events]
  "Post EVENTS one by one, a timer tick apart so apps keep up."
  (if (deref playing)
      (minibuffer.message "A keyboard macro is already running")
      (do
        (fn step [i]
          (if-let [e (nth events i)]
                  (do
                    (: (hs.eventtap.event.newKeyEvent e.f e.c e.d) :post)
                    (reset! playing
                            (hs.timer.doAfter step-delay #(step (inc i)))))
                  (reset! playing nil)))
        (reset! playing true)
        (step 0)
        nil)))

(fn call-last []
  "Replay the last macro, like kmacro-call-macro."
  (if (deref recording)
      (minibuffer.message "Can't replay while defining a keyboard macro")
      (let [events (hs.settings.get last-key)]
        (if (and events (> (count events) 0))
            (play events)
            (minibuffer.message "No keyboard macro defined")))))

(fn named [] (or (hs.settings.get named-key) {}))

(fn name-last []
  "Keep the last macro under a name, like kmacro-name-last-macro."
  (let [events (hs.settings.get last-key)]
    (if (not events)
        (minibuffer.message "No keyboard macro defined")
        (minibuffer.completing-read "Name for the last macro: " []
                                    {:on-accept (fn [_ input]
                                                  (let [name (str.trim input)]
                                                    (if (= name "")
                                                        (minibuffer.message "No name given")
                                                        (do
                                                          (hs.settings.set named-key
                                                                           (assoc (named)
                                                                                  name
                                                                                  events))
                                                          (minibuffer.message (.. "Saved macro "
                                                                                  name))))))}))))

(fn read-named [prompt f]
  (let [saved (named)
        names (sort (map first saved))]
    (if (= (count names) 0)
        (minibuffer.message "No named keyboard macros")
        (minibuffer.completing-read prompt
                                    (map (fn [name]
                                           {:text name
                                            :annotation (.. (key-downs (. saved
                                                                          name))
                                                            " keys")})
                                         names)
                                    {:on-accept (fn [c]
                                                  (when c
                                                    (f c.text (. saved c.text))))}))))

(fn run-named []
  "Replay a named macro; it becomes the last one."
  (read-named "Run macro: "
              (fn [_ events]
                (hs.settings.set last-key events)
                ;; Let the minibuffer's key-up go by first.
                (hs.timer.doAfter 0.1 #(play events)))))

(fn delete-named []
  "Forget a named macro."
  (read-named "Delete macro: "
              (fn [name]
                (hs.settings.set named-key (dissoc (named) name))
                (minibuffer.message (.. "Deleted macro " name)))))

(fn history-count []
  "The number of kept macros: the last one and the named ones."
  (+ (if (hs.settings.get last-key) 1 0) (count (named))))

(fn clear-history []
  "Forget the last macro and every named one, and drop a recording in progress."
  (when-let [{: tap : menubar} (deref recording)] (tap:stop)
            (when menubar (menubar:delete)) (reset! recording nil))
  (hs.settings.clear last-key)
  (hs.settings.clear named-key)
  (minibuffer.clear-history))

(fn confirm-clear []
  "Forget every keyboard macro after asking."
  (minibuffer.y-or-n-p "Forget every keyboard macro?"
                       #(do
                          (clear-history)
                          (minibuffer.message "Keyboard macros cleared"))))

{: start
 : stop
 : toggle
 : recording?
 : call-last
 : name-last
 : run-named
 : delete-named
 : history-count
 : clear-history
 : confirm-clear
 : trim-leader
 : play}
