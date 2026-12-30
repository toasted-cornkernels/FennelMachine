"
Emacs style echo area and minibuffer along the bottom of the screen, drawn like
the which-key panel.

`message` shows text in the echo area for a few seconds; while the minibuffer
is reading, it is shown after the input as ` [text]` instead.

`completing-read` reads a line with Emacs editing keys and narrows a collection
of candidates as you type, vertico/orderless style: space-separated terms match
in any order, anywhere in a candidate.

  C-n C-p TAB S-TAB <down> <up>   select the next/previous candidate
  C-v M-v                         scroll the candidates by a page
  RET C-m                         accept (RET passes its modifiers on)
  C-g ESC                         quit
  C-a C-e C-b C-f M-b M-f         move
  DEL C-d M-DEL C-w M-d C-k C-u   delete and kill
  C-y s-v                         yank the last kill / paste the clipboard

The keys arrive here before any input method sees them, so with 2-Set Korean
or a Japanese romaji source selected, the minibuffer composes Hangul or kana
itself (`lib.input-compose`); DEL takes back the last key of the composition.
Chords given to `pass-through`, such as the input method switches, go on to
the system without ending the session.
"

(require-macros :lib.clojure)
(local which-key (require :lib.which-key))
(local {: palette
        : font-name
        : font-size
        : emacs-key
        : pad-x
        : pad-y
        : line-spacing} (require :lib.which-key))

(local {: atom
        : deref
        : reset!
        : swap!
        : assoc
        : dissoc
        : map
        : filter
        : concat
        : range
        : conj!
        : index-of
        : inc
        : some?} (require :lib.core))

(local str (require :lib.string))
(local {: release} (require :lib.canvas))
(local input-compose (require :lib.input-compose))

(local max-rows 10)
(local echo-seconds 3)
(local flash-seconds 1.5)

(local canvas (atom nil))
(local echo-timer (atom nil))
(local session (atom nil))
;; The last completing-read, for `repeat`: its prompt, collection, opts, and
;; the input and selected text it ended with.
(local last-read (atom nil))
;; Chords that pass through to the system without ending the session.
(local passing (atom {}))
(local scheme-indicators {:hangul "한" :hiragana "あ" :katakana "ア"})

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn styled [s color bg]
  (hs.styledtext.new s
                     {:font {:name font-name :size font-size}
                      :color {:hex color}
                      :backgroundColor (when bg {:hex bg})}))

(fn right-aligned [s color]
  (hs.styledtext.new s
                     {:font {:name font-name :size font-size}
                      :color {:hex color}
                      :paragraphStyle {:alignment :right}}))

(local line-height (. (hs.drawing.getTextDrawingSize :M
                                                     {:font font-name
                                                      :size font-size})
                      :h))

(local row-height (+ line-height line-spacing))

(fn screen-frame []
  (which-key.bottom-frame (or (hs.screen.mainScreen) (hs.screen.primaryScreen))))

(fn max-chars []
  (math.floor (/ (- (. (screen-frame) :w) (* 2 pad-x)) (which-key.char-width))))

(fn hide []
  (when-let [timer (deref echo-timer)] (: timer :stop) (reset! echo-timer nil))
  (when-let [c (deref canvas)] (release c) (reset! canvas nil)))

(fn draw [lines selected-line]
  "Show LINES, each {:left styled-text :right styled-text? :bg colour?}, in a full-width
  strip at the bottom of the screen, highlighting line SELECTED-LINE."
  (let [frame (screen-frame)
        h (+ (* (length lines) row-height) (* 2 pad-y))
        rect {:x frame.x :y (- (+ frame.y frame.h) h) :w frame.w : h}
        elements [{:type :rectangle :action :fill :fillColor {:hex palette.bg}}
                  {:type :rectangle
                   :action :fill
                   :fillColor {:hex palette.border}
                   :frame {:x 0 :y 0 :w frame.w :h 1}}]]
    (when selected-line
      (conj! elements {:type :rectangle
                       :action :fill
                       :fillColor {:hex palette.selection}
                       :frame {:x 0
                               :y (+ pad-y (* (- selected-line 1) row-height))
                               :w frame.w
                               :h row-height}}))
    (each [i line (ipairs lines)]
      (let [text-frame {:x pad-x
                        :y (+ pad-y (* (- i 1) row-height))
                        :w (- frame.w (* 2 pad-x))
                        :h (+ line-height 2)}]
        (when line.bg
          (conj! elements {:type :rectangle
                           :action :fill
                           :fillColor {:hex line.bg}
                           :frame {:x 0
                                   :y text-frame.y
                                   :w frame.w
                                   :h row-height}}))
        (conj! elements {:type :text :text line.left :frame text-frame})
        (when line.right
          (conj! elements {:type :text :text line.right :frame text-frame}))))
    (when (not (deref canvas))
      (reset! canvas
              (doto (hs.canvas.new rect)
                (: :level hs.canvas.windowLevels.overlay)
                (: :behavior [:canJoinAllSpaces :stationary]))))
    (doto (deref canvas)
      (: :frame rect)
      (: :replaceElements elements)
      (: :show))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Text helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn width [s] (or (utf8.len s) (length s)))

(fn truncate [s n]
  (if (<= (width s) n) s
      (<= n 1) ""
      (.. (s:sub 1 (- (utf8.offset s n) 1)) "…")))

(fn highlighted [text terms color]
  "TEXT with the first match of each of TERMS in the match colour."
  (let [lower (text:lower)
        mask {}
        masked? (fn [i]
                  (not (not (. mask i))))]
    (doseq [term terms]
           (let [(s e) (lower:find term 1 true)]
             (when s
               (for [k s e] (tset mask k true)))))

    (fn run-end [m j]
      (if (and (< j (length text)) (= m (masked? (+ j 1))))
          (run-end m (+ j 1))
          j))

    (loop [i 1 out (styled "" color)]
          (if (<= i (length text))
              (let [m (masked? i)
                    j (run-end m i)]
                (recur (+ j 1)
                       (.. out (styled (text:sub i j) (if m palette.key color)))))
              out))))

(fn prev-char [s i]
  "Byte position of the character before position I (0 = start)."
  (if (<= i 0)
      0
      (let [n (utf8.len s 1 i)]
        (if (and n (> n 1)) (- (utf8.offset s n) 1) 0))))

(fn next-char [s i]
  (if (>= i (length s)) (length s)
      (let [o (utf8.offset s 2 (+ i 1))]
        (if o (- o 1) (length s)))))

(fn word-char? [s i]
  (let [c (s:sub i i)]
    (or (c:match "[%w_]") (>= (c:byte) 128))))

(fn back-while [pred p]
  (if (and (> p 0) (pred p)) (back-while pred (- p 1)) p))

(fn forward-while [pred n p]
  (if (and (< p n) (pred (+ p 1))) (forward-while pred n (+ p 1)) p))

(fn backward-word-pos [s i]
  (->> i
       (back-while #(not (word-char? s $1)))
       (back-while #(word-char? s $1))))

(fn forward-word-pos [s i]
  (->> i
       (forward-while #(not (word-char? s $1)) (length s))
       (forward-while #(word-char? s $1) (length s))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Completion
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn terms-of [input]
  (icollect [term (string.gmatch (input:lower) "%S+")]
    term))

(fn score [candidate terms]
  "Lower is better: 0 per term matching at the start, 1 at a word start, 2
  elsewhere. nil when a term does not match at all."
  (accumulate [total 0 _ term (ipairs terms) &until (not total)]
    (let [pos (candidate.haystack:find term 1 true)]
      (if (not pos) nil (= pos 1) total
          (: (candidate.haystack:sub (- pos 1) (- pos 1)) :match "[%w_]")
          (+ total 2) (+ total 1)))))

(fn normalize [candidate]
  (set candidate.text (candidate.text:gsub "%s+" " "))
  (set candidate.haystack (: (if candidate.keywords
                                 (.. candidate.text " " candidate.keywords)
                                 candidate.text)
                             :lower))
  candidate)

(fn dynamic-candidates []
  "The candidates computed from the input by the session's :dynamic function."
  (let [{: dynamic : input} (deref session)]
    (if dynamic
        (let [(ok result) (pcall dynamic input)]
          (if (and ok result)
              (do
                (doseq [key [:before :after :only] c (or (. result key) [])]
                       (normalize c))
                result)
              (do
                (when (not ok)
                  (print (.. "minibuffer dynamic: " (tostring result))))
                {})))
        {})))

(fn refilter []
  (let [{: input} (deref session)
        terms (terms-of input)
        exact (: (input:lower) :match "^%s*(.-)%s*$")
        dynamic (dynamic-candidates)
        ;; icollect and conj!: this runs on every keystroke.
        scored (if dynamic.only []
                   (icollect [i c (ipairs (or (. (deref session) :collection)
                                              []))]
                     (let [s (score c terms)
                           ;; A candidate that is exactly the input goes first.
                           s (if (and s (= (c.text:lower) exact))
                                 -1
                                 s)]
                       (when s {: c : s : i}))))
        matches (or dynamic.only (icollect [_ c (ipairs (or dynamic.before []))]
                                   c))]
    (table.sort scored #(if (= $1.s $2.s) (< $1.i $2.i) (< $1.s $2.s)))
    (each [_ x (ipairs scored)] (conj! matches x.c))
    (when (not dynamic.only)
      (each [_ c (ipairs (or dynamic.after []))]
        (conj! matches c)))
    (swap! session assoc :terms terms :matches matches :selected 1 :offset 0)))

(fn select [index]
  (let [{: matches : offset} (deref session)
        n (length matches)]
    (when (> n 0)
      (let [selected (+ 1 (% (- index 1) n))]
        (swap! session assoc :selected selected :offset
               (if (< selected (+ offset 1)) (- selected 1)
                   (> selected (+ offset max-rows)) (- selected max-rows)
                   offset))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Rendering the minibuffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn prompt-line []
  (let [{: input
         : point
         : matches
         : selected
         : view
         : collection
         : suffix
         : prompt} (deref session)
        count (if view
                  ""
                  collection
                  (string.format "%d/%d "
                                 (if (> (length matches) 0) selected 0)
                                 (length matches))
                  "…/… ")
        suffix (when suffix
                 (let [(ok text) (pcall suffix input)]
                   (if ok text (do
                                 (print (.. "minibuffer suffix: "
                                            (tostring text)))
                                 nil))))
        flash (. (deref session) :flash)
        indicator (. scheme-indicators
                     (input-compose.scheme (hs.keycodes.currentSourceID)))
        after (input:sub (+ point 1))
        cursor-end (next-char input point)
        under (if (= point (length input)) " "
                  (input:sub (+ point 1) cursor-end))]
    (.. (styled count palette.dim)
        (if indicator (styled (.. indicator " ") palette.key)
            (styled "" palette.fg)) (styled prompt palette.prefix)
        (styled (input:sub 1 point) palette.fg)
        (styled under palette.bg palette.key)
        (styled (if (= point (length input))
                    ""
                    (after:sub (+ (length under) 1)))
                palette.fg)
        (if suffix
            (.. (styled "  " palette.fg)
                (styled suffix palette.fg palette.selection))
            (styled "" palette.fg))
        (if flash (styled (.. " [" flash "]") palette.dim)
            (styled "" palette.fg)))))

(fn render-view []
  (let [view (. (deref session) :view)
        (ok lines) (pcall view (prompt-line))]
    (if ok
        (draw lines nil)
        (do
          (print (.. "minibuffer view: " (tostring lines)))
          (draw [{:left (prompt-line)}] nil)))))

(fn render-candidates []
  (let [chars (max-chars)
        input-line {:left (prompt-line)}
        {: matches : offset : selected : terms} (deref session)
        row (fn [i]
              (let [c (. matches i)
                    annotation (or c.annotation "")
                    room (- chars (width annotation) 2)]
                {:left (highlighted (truncate c.text room) terms palette.fg)
                 :right (right-aligned annotation palette.dim)}))
        shown (range (+ offset 1) (+ (math.min (length matches)
                                               (+ offset max-rows))
                                     1))]
    (draw (concat [input-line] (map row shown))
          (when (> (length matches) 0)
            (+ 1 (- selected offset))))))

(fn render []
  (if (. (deref session) :view) (render-view) (render-candidates))
  (let [{: on-change : matches : selected : input} (deref session)]
    (when on-change
      (let [(ok err) (pcall on-change matches (. matches selected) input)]
        (when (not ok)
          (print (.. "minibuffer on-change: " (tostring err))))))))

(fn flash [text]
  (swap! session assoc :flash text)
  (let [{: flash-timer : tap} (deref session)]
    (when flash-timer (: flash-timer :stop))
    (swap! session assoc :flash-timer
           (hs.timer.doAfter flash-seconds
                             ;; The tap tells whether it is still this session.
                             #(when (= (?. (deref session) :tap) tap)
                                (swap! session assoc :flash nil)
                                (render))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Editing commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn set-input [input point]
  (let [changed (not= input (. (deref session) :input))]
    (swap! session assoc :input input :point point)
    (when changed (refilter))))

(fn insert [text]
  (let [text (text:gsub "[%c]" " ")
        {: input : point} (deref session)]
    (set-input (.. (input:sub 1 point) text (input:sub (+ point 1)))
               (+ point (length text)))))

(fn delete-region [from to kill?]
  "Delete input bytes FROM+1..TO, saving them as the last kill if KILL?."
  (let [{: input} (deref session)
        from (math.max 0 from)
        to (math.min (length input) to)]
    (when (< from to)
      (when kill?
        (swap! session assoc :kill (input:sub (+ from 1) to)))
      (set-input (.. (input:sub 1 from) (input:sub (+ to 1))) from))))

(fn move [point] (swap! session assoc :point point))

(fn set-run [{: start : text : scheme} keys final?]
  "Show what SCHEME makes of the typed KEYS in place of the composition run's
  TEXT at START, ending the run if FINAL? or KEYS is empty."
  (let [{: input} (deref session)
        composed (if (= keys "") ""
                     (input-compose.compose scheme keys final?))]
    (set-input (.. (input:sub 1 start) composed
                   (input:sub (+ start (length text) 1)))
               (+ start (length composed)))
    (swap! session assoc :run
           (when (and (not final?) (not= keys ""))
             {: start :text composed : keys : scheme}))))

(fn compose-key [scheme chars]
  "Add CHARS to the composition run, starting one at point."
  (let [{: point : run} (deref session)
        run (or run {:start point :text "" :keys "" : scheme})]
    (set-run run (.. run.keys chars))))

(fn compose-back [{: run}]
  (set-run run (run.keys:sub 1 -2)))

(fn end-run []
  (when-let [run (. (deref session) :run)] (set-run run run.keys true)))

(fn next-candidate [{: selected}] (select (+ selected 1)))
(fn previous-candidate [{: selected}] (select (- selected 1)))
(fn page-down [{: matches : selected}]
  (select (math.min (length matches) (+ selected max-rows))))

(fn page-up [{: selected}]
  (select (math.max 1 (- selected max-rows))))

(fn delete-forward [{: input : point}]
  (delete-region point (next-char input point)))

(fn kill-word-back [{: input : point}]
  (delete-region (backward-word-pos input point) point true))

;; Each command is called with the session.
(local commands {:C-a #(move 0)
                 :home #(move 0)
                 :C-e #(move (length $1.input))
                 :end #(move (length $1.input))
                 :C-b #(move (prev-char $1.input $1.point))
                 :<left> #(move (prev-char $1.input $1.point))
                 :C-f #(move (next-char $1.input $1.point))
                 :<right> #(move (next-char $1.input $1.point))
                 :M-b #(move (backward-word-pos $1.input $1.point))
                 :M-f #(move (forward-word-pos $1.input $1.point))
                 :DEL #(delete-region (prev-char $1.input $1.point) $1.point)
                 :C-d delete-forward
                 :forwarddelete delete-forward
                 :M-DEL kill-word-back
                 :C-w kill-word-back
                 :M-d #(delete-region $1.point
                                      (forward-word-pos $1.input $1.point) true)
                 :C-k #(delete-region $1.point (length $1.input) true)
                 :C-u #(delete-region 0 $1.point true)
                 :C-y #(insert (or $1.kill (hs.pasteboard.getContents) ""))
                 :C-n next-candidate
                 :<down> next-candidate
                 :TAB next-candidate
                 :C-p previous-candidate
                 :<up> previous-candidate
                 :S-TAB previous-candidate
                 :C-v page-down
                 :pagedown page-down
                 :M-v page-up
                 :pageup page-up})

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sessions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn close []
  "End the current minibuffer session, returning it."
  (let [s (deref session)]
    (when s
      ;; Unless `clear-history` has forgotten it meanwhile.
      (when (and s.repeat (= s.repeat (deref last-read)))
        (let [c (. s.matches s.selected)]
          (swap! last-read assoc :collection s.collection :input s.input
                 :selected (and c c.text))))
      (: s.tap :stop)
      (when s.flash-timer (: s.flash-timer :stop))
      (reset! session nil)
      (hide))
    s))

(fn cancel []
  (let [s (close)]
    (when (and s s.on-cancel) (s.on-cancel))))

(fn accept [flags]
  (when-let [s (close)] (s.on-accept (. s.matches s.selected) s.input flags)))

(fn mods-of [flags]
  (filter #(. flags $1) [:ctrl :alt :shift :cmd]))

(fn run-action [action]
  "Close the session and call ACTION with the selected candidate and the input."
  (when-let [s (close)] (action (. s.matches s.selected) s.input)))

(fn on-key [event]
  (let [key (. hs.keycodes.map (: event :getKeyCode))
        flags (: event :getFlags)
        chars (: event :getCharacters)
        autorepeat? (= 1
                       (: event :getProperty
                          hs.eventtap.event.properties.keyboardEventAutorepeat))
        desc (and key (emacs-key (mods-of flags) key))
        command (. commands desc)
        scheme (when (not (or flags.cmd flags.ctrl flags.alt))
                 (input-compose.scheme (hs.keycodes.currentSourceID)))
        ;; The key as typed on U.S. QWERTY, which the schemes are laid out on:
        ;; under an input method, CHARS may already be its translation.
        typed (when (and scheme key (= (length key) 1))
                (if (not flags.shift) key
                    (key:find "^%a$") (key:upper)
                    nil))
        compose? (input-compose.composes? scheme typed)
        run (. (deref session) :run)
        _ (when (and run
                     (not (and (= scheme run.scheme)
                               (or compose? (= desc :DEL)))))
            (end-run))
        {: actions : keys : run} (deref session)
        action (and desc actions (. actions desc))
        key-fn (and desc keys (if (= (type keys) :function)
                                  #(keys desc chars)
                                  (. keys desc)))]
    (if action (do
                 (run-action action) true)
        ;; A session key that declines (returns false) gets the usual meaning.
        (and key-fn (key-fn)) (do
                               (end-run)
                               (render)
                               true) compose?
        (do
          (compose-key scheme typed)
          (render) true) (and run (= desc :DEL))
        (do
          (compose-back (deref session))
          (render) true) (and flags.cmd (= key :v))
        (do
          (insert (or (hs.pasteboard.getContents) ""))
          (render)
          true) (or (= key :return) (= key :padenter))
        (do
          (accept flags) true)
        ;; C-m is RET, as in Emacs, so it's not a C-RET.
        (= desc :C-m) (do
                       (accept (dissoc flags :ctrl))
                       true) (. (deref passing) desc)
        (do
          ;; Once the system has handled it, e.g. switched the input source.
          (hs.timer.doAfter 0.1 #(when (deref session) (render)))
          false)
        ;; Other Cmd shortcuts belong to the system, e.g. Cmd-Tab.
        flags.cmd (do
                   (cancel) false)
        (or (= key :escape) (= desc :C-g))
        (do
          (cancel) true) command
        (do
          (command (deref session))
          (render) true) (or flags.ctrl flags.alt)
        (do
          ;; Ignore the auto-repeat of a still-held hotkey.
          (when (not autorepeat?)
            (flash (.. desc " is undefined"))
            (render))
          true) (and chars (not= chars "") (not (chars:match "%c")))
        (do
          (insert chars)
          (render) true) true)))

(fn completing-read [prompt collection opts]
  "Read a line in the minibuffer, narrowing COLLECTION as you type.

  COLLECTION is a list of {:text :annotation :keywords} tables, where the
  optional :keywords also match but are not shown (other keys are kept), or
  nil while it is still being gathered; see `set-collection`. OPTS:
    :on-accept (fn [candidate input flags])  RET, with the selected candidate
                                              (nil without matches)
    :on-cancel (fn [])                        C-g / ESC
    :on-change (fn [matches selected input])  after every redisplay
    :dynamic (fn [input])                     candidates computed from the input:
                                              {:before [..] :after [..]} around the
                                              matches of COLLECTION, or {:only [..]}
                                              instead of them; not filtered
    :actions {key (fn [candidate input])}     extra keys such as s-l that end the read
                                              and act on the selection
    :keys {key (fn [])}                       extra keys that keep reading, e.g. to
                                              move a calendar; return false to give
                                              the key its usual meaning. Or one
                                              (fn [key chars]) for every key
    :view (fn [prompt-line])                  the lines ({:left :right} styled text,
                                              :bg a line's background colour)
                                              to show instead of the candidates;
                                              include PROMPT-LINE, the input line
    :suffix (fn [input])                      text shown highlighted after the input,
                                              e.g. how it is read
    :no-repeat true                           leave it out of `repeat`"
  (close)
  (hide)
  (let [record (when (not opts.no-repeat) {: prompt : opts})]
    (reset! session {: prompt
                     :input ""
                     :point 0
                     :matches []
                     :selected 1
                     :offset 0
                     :terms []
                     :on-accept (or opts.on-accept #nil)
                     :on-cancel opts.on-cancel
                     :on-change opts.on-change
                     :dynamic opts.dynamic
                     :actions opts.actions
                     :keys opts.keys
                     :view opts.view
                     :suffix opts.suffix
                     :repeat record
                     :tap (hs.eventtap.new [hs.eventtap.event.types.keyDown]
                                           on-key)})
    (when record
      (reset! last-read record)))
  (when collection
    (swap! session assoc :collection (map normalize collection)))
  (refilter)
  (render)
  (: (. (deref session) :tap) :start))

(fn set-collection [collection]
  "Supply the collection of the active `completing-read`."
  (when (deref session)
    (each [_ c (ipairs collection)] (normalize c))
    (swap! session assoc :collection collection)
    (refilter)
    (render)))

(fn refresh []
  "Recompute the candidates of the active `completing-read`, e.g. when results
  of its :dynamic function arrive asynchronously. The selection stays on the
  same candidate when it is still there."
  (when (deref session)
    (let [{: matches : selected} (deref session)
          current (. matches selected)]
      (refilter)
      (each [i c (ipairs (. (deref session) :matches))]
        (when (= c current) (select i))))
    (render)))

(fn message [text seconds unlogged?]
  "Show TEXT in the echo area, like Emacs' `message`. It is also printed to
  the Hammerspoon console, which plays the part of *Messages*, unless
  UNLOGGED?."
  (let [text (tostring text)]
    (when (not unlogged?) (print (.. "message: " text)))
    (if (deref session)
        (do
          (flash text)
          (render))
        (do
          (draw (map (fn [line]
                       {:left (styled (truncate line (max-chars)) palette.fg)})
                     (str.split text "\n")))
          (when-let [timer (deref echo-timer)] (: timer :stop))
          (reset! echo-timer (hs.timer.doAfter (or seconds echo-seconds) hide))))))

(fn y-or-n-p [prompt on-yes on-no]
  "Ask PROMPT in the minibuffer and call ON-YES after y, or ON-NO (if any)
  after n, C-g or ESC."
  (let [no #(if on-no (on-no) (message :Quit))]
    (completing-read (.. prompt " (y or n) ") []
                     {:actions {:y #(on-yes) :n no}
                      :no-repeat true
                      :on-accept no
                      :on-cancel no})))

(fn repeat []
  "Reopen the last minibuffer session with its input and selection, like
  vertico-repeat."
  (if-let [{: prompt : collection : opts : input : selected} (deref last-read)]
          (do
            (completing-read prompt collection opts)
            (when (and input (not= input ""))
              (set-input input (length input)))
            (when-let [i
                       (and selected
                            (index-of #(= $1.text selected)
                                      (. (deref session) :matches)))]
                      (select (inc i)))
            (render)) (message "No earlier minibuffer session")))

(fn pass-through [desc]
  "Let the chord DESC, e.g. s-K, go on to the system while the minibuffer reads,
  without ending the session, as for a hotkey that switches the input method."
  (swap! passing assoc desc true)
  nil)

(fn clear-history []
  "Forget the last session, so `repeat` can't bring back its input."
  (reset! last-read nil))

{: message
 :history-count #(if (deref last-read) 1 0)
 : clear-history
 :clear (fn []
          "Clear the echo area unless the minibuffer is reading."
          (when (not (deref session)) (hide)))
 : completing-read
 : pass-through
 : repeat
 : max-chars
 :set-input (fn [input]
              "Replace the input of the active `completing-read`."
              (when (deref session)
                (swap! session dissoc :run)
                (set-input input (length input))
                (render)))
 : set-collection
 : refresh
 : y-or-n-p
 :active? (fn [] (some? (deref session)))
 :abort cancel
 :current (fn [] {:canvas (deref canvas) :session (deref session)})}
