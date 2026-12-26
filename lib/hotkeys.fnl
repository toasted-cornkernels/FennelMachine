"
A registry of hotkeys for the describe commands. `install` wraps hs.hotkey.new
(which hs.hotkey.bind and hs.hotkey.modal:bind both go through) to remember
each hotkey's chord, callback and the code that bound it, and the helpers here
render chords in Emacs notation and find where a function was defined.
"

(require-macros :lib.clojure)
(local which-key (require :lib.which-key))
(local {: assoc!
        : get
        : keep
        : filter
        : map
        : map-indexed
        : some
        : find-first
        : drop
        : seq
        : apply
        : fn?} (require :lib.core))

(local str (require :lib.string))

;; Weak-keyed by hotkey, so records go with their hotkeys. Filled in place
;; (like a WeakHashMap), as copying it on every hotkey would cost too much.
(local records (setmetatable {} {:__mode :k}))

(local compiler (let [(ok c) (pcall require :fennel.compiler)] (when ok c)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Chords
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local mod-names [[:ctrl [:ctrl :control "⌃"]]
                  [:alt [:alt :option "⌥"]]
                  [:shift [:shift "⇧"]]
                  [:cmd [:cmd :command "⌘"]]])

(local plain-keys {:space true
                   :tab true
                   :return true
                   :escape true
                   :delete true
                   :left true
                   :right true
                   :up true
                   :down true})

(fn normalize-mods [mods]
  "MODS in any form hs.hotkey accepts, as an ordered subset of
  [:ctrl :alt :shift :cmd]."
  (let [s (string.lower (if (= (type mods) :table)
                            (table.concat mods " ")
                            (tostring (or mods ""))))]
    (keep (fn [[mod names]]
            (when (some #(s:find $1 1 true) names)
              mod)) mod-names)))

(fn key-name [key]
  (if (= (type key) :number)
      (or (. hs.keycodes.map key) (tostring key))
      (let [k (tostring key)]
        (if (. hs.keycodes.map (k:lower)) (k:lower) k))))

(fn chord [mods key]
  "MODS + KEY in Emacs notation: s-SPC, C-<f2>, M-{, s-J."
  (let [key (key-name key)
        key (if (and (> (or (utf8.len key) (length key)) 1)
                     (not (. plain-keys key)))
                (.. "<" key ">")
                key)]
    (which-key.emacs-key (normalize-mods mods) key)))

(fn event-chord [event]
  "The chord of a keyDown EVENT in Emacs notation."
  (let [flags (: event :getFlags)]
    (chord (filter #(. flags $1) [:ctrl :alt :shift :cmd])
           (: event :getKeyCode))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Source locations and docstrings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn lua-location [source line]
  "Map a Lua chunk SOURCE and LINE back to the Fennel file and line, if any."
  (when-let [file (and source (source:match "^@(.+)$"))]
            (if-let [entry (?. compiler :sourcemap source line)]
                    {:file (. entry 1) :line (. entry 2)} {: file : line})))

(fn fn-location [f]
  "Where function F was defined, as {:file :line}; nil for C functions."
  (when (= (type f) :function)
    (let [info (debug.getinfo f :S)]
      (when (not= info.what :C)
        (lua-location info.source info.linedefined)))))

(fn dedent [s]
  (let [lines (str.split s "\n")
        indent (-?>> (drop 1 lines)
                     (filter #($1:match "%S"))
                     (map #(length ($1:match "^%s*")))
                     (seq)
                     (apply math.min))
        out (map-indexed (fn [i l]
                           (if (and (> i 0) indent) (l:sub (+ indent 1)) l))
                         lines)]
    (str.trim (str.join "\n" out))))

(fn docstring [f]
  "The docstring of Fennel function F, dedented, or nil."
  (let [fennel (require :fennel)
        doc (and (= (type f) :function) (fennel.metadata:get f :fnl/docstring))]
    (when (and doc (doc:match "%S"))
      (dedent doc))))

(fn caller-location []
  "The first stack frame outside hs.hotkey and this module."
  ;; The loop is a tail call, so stack levels count as from this function.
  (loop [level 3] (when (< level 30)
                    (when-let [info (debug.getinfo level :Sl)]
                              (if (and (info.source:match "^@")
                                       (not (info.source:match "/hotkey%.lua$"))
                                       (not (info.source:match "/lib/hotkeys%.fnl$")))
                                  (lua-location info.source info.currentline)
                                  (recur (+ level 1)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn install []
  "Wrap hs.hotkey.new so every hotkey created from now on is recorded."
  (when (not (rawget hs.hotkey :_recorded))
    (let [original hs.hotkey.new]
      (set hs.hotkey._recorded true)
      (set hs.hotkey.new (fn [mods key message pressed released repeat]
                           (let [hk (original mods key message pressed released
                                              repeat)
                                 ;; hs.hotkey.new shifts the callbacks left when the message
                                 ;; is omitted, nil included.
                                 [p r rp] (if (or (= message nil) (fn? message))
                                              [message pressed released]
                                              [pressed released repeat])
                                 f (or p r rp)]
                             (assoc! records hk
                                     {:chord (chord mods key)
                                      :mods (normalize-mods mods)
                                      :key (key-name key)
                                      :message (when (= (type message) :string)
                                                 message)
                                      :fn f
                                      :location (fn-location f)
                                      :caller (caller-location)})
                             hk))))))

(fn active []
  "The hotkeys currently enabled (the topmost one per chord) as records."
  (map (fn [hk]
         (or (get records hk) {:chord hk.idx :message hk.msg}))
       (hs.hotkey.getHotkeys)))

(fn lookup [chord-str]
  "The enabled hotkey record for CHORD-STR, e.g. \"s-SPC\", or nil."
  (find-first #(= $1.chord chord-str) (active)))

{: install
 : chord
 : event-chord
 : normalize-mods
 : active
 : lookup
 : fn-location
 : docstring}
