"
A less-like viewer for long help text: a panel above the echo area showing one
screen at a time. Lines are plain strings (which may contain newlines) or lists
of [text face] segments, with faces :fg :heading :key and :dim. Long lines wrap,
segmented ones with a hanging indent under their second segment.

  j k C-n C-p <down> <up> RET     scroll a line
  SPC f C-v <pagedown>            next page
  b DEL M-v <pageup>              previous page
  d u                             half a page down / up
  g < M-< <home>  G > M-> <end>   top / bottom
  / n N                           search, next / previous match
  M-w                             copy the text
  o                               open it in an Emacs *Hammerspoon Help* buffer
  s                               visit the source in Emacs, when there is one
  ?                               list these keys in the echo area
  q ESC C-g                       quit; Cmd chords quit and pass through
"

(require-macros :lib.clojure)
(local which-key (require :lib.which-key))
(local {: palette : font-name : font-size} (require :lib.which-key))
(local hotkeys (require :lib.hotkeys))
(local minibuffer (require :lib.minibuffer))
(local {: atom
        : deref
        : reset!
        : swap!
        : assoc
        : map
        : reduce
        : range
        : conj!
        : string?
        : some?} (require :lib.core))

(local str (require :lib.string))
(local {: release} (require :lib.canvas))

;; Faces name palette roles, read as drawn so a theme switch shows at once.
(local faces {:fg :fg :heading :prefix :key :key :dim :dim})
(local pad-x 18)
(local pad-y 12)
(local max-cols 110)
(local buffer-name "*Hammerspoon Help*")

(local line-height (. (hs.drawing.getTextDrawingSize :M
                                                     {:font font-name
                                                      :size font-size})
                      :h))

(local hud (atom nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lines
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn segments [line]
  "LINE as a list of [text face] segments."
  (if (string? line) [[line :fg]] (map (fn [seg]
                                         (if (string? seg) [seg :fg] seg))
                                       line)))

(fn expand-line [line]
  (if (string? line)
      (map (fn [l]
             [[(l:gsub "\t" "    ") :fg]]) (str.split line "\n"))
      [(map (fn [[text face]]
              [(: (tostring text) :gsub "\t" "    ") face])
            (segments line))]))

(fn expand [lines]
  "Split string lines on newlines and expand tabs."
  (reduce (fn [acc line] (reduce conj! acc (expand-line line))) [] lines))

(fn plain [segs]
  (table.concat (map (fn [[text]] text) segs)))

(fn width [s] (or (utf8.len s) (length s)))

(fn break-at [chars start avail]
  "The last index of the row from START: the last space within AVAIL, or a
  hard break."
  (let [n (length chars)]
    (if (<= (- n start) (- avail 1))
        n
        (let [i (loop [i (+ start avail -1)]
                      (if (and (> i start) (not= (. chars i 1) " "))
                          (recur (- i 1))
                          i))]
          (if (> i start) i (+ start avail -1))))))

(fn skip-spaces [chars i]
  (if (and (<= i (length chars)) (= (. chars i 1) " "))
      (skip-spaces chars (+ i 1))
      i))

(fn add-char [row [c face]]
  "ROW, built in place, with character C of FACE, joined to a run of its face."
  (let [run (. row (length row))]
    (if (and run (= (. run 2) face))
        (do
          (tset run 1 (.. (. run 1) c))
          row)
        (conj! row [c face]))))

(fn wrap [segs cols]
  "Break SEGS into rows of at most COLS characters, preferring spaces."
  (let [chars (reduce (fn [acc [text face]]
                        (each [c (text:gmatch utf8.charpattern)]
                          (conj! acc [c face]))
                        acc) [] segs)
        n (length chars)
        hang (if (> (length segs) 1)
                 (math.min (width (. segs 1 1)) (// cols 2))
                 0)]
    (if (= n 0)
        [[]]
        (loop [start 1 rows []]
              (if (> start n)
                  rows
                  (let [first? (= (length rows) 0)
                        stop (break-at chars start
                                       (if first? cols (- cols hang)))
                        row (reduce (fn [row i] (add-char row (. chars i)))
                                    (if first? [] [[(string.rep " " hang) :fg]])
                                    (range start (+ stop 1)))]
                    (recur (skip-spaces chars (+ stop 1)) (conj! rows row))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn styled [text face]
  (hs.styledtext.new text
                     {:font {:name font-name :size font-size}
                      :color {:hex (or (. palette (. faces face)) face)}
                      :paragraphStyle {:lineBreak :clip}}))

(fn styled-row [row]
  (reduce (fn [st [text face]] (.. st (styled text face))) (styled "" :fg) row))

(fn max-top []
  (let [{: rows : page} (deref hud)]
    (math.max 1 (+ (- (length rows) page) 1))))

(fn position []
  (let [{: top : page : rows} (deref hud)
        bottom (+ top page -1)
        n (length rows)]
    (if (and (= top 1) (>= bottom n)) :All
        (= top 1) :Top
        (>= bottom n) :Bot
        (.. (math.floor (* 100 (/ (- top 1) (- n page)))) "%"))))

(fn mode-line []
  (let [{: top : rows : query : source : cols} (deref hud)
        left (.. " " (position) "  L" top "/" (length rows)
                 (if query (.. "  /" query) ""))
        right (.. "q quit  SPC b page  / search  M-w copy  o Emacs"
                  (if source "  s source" "") "  ? keys ")
        gap (math.max 2 (- cols (width left) (width right)))]
    (.. (styled left :fg) (styled (string.rep " " gap) :fg) (styled right :dim))))

(fn render []
  (let [{: w : h :page page-size : top : rows :match matched : title : canvas} (deref hud)
        body-y (+ pad-y line-height 8)
        elements [{:type :rectangle
                   :action :fill
                   :fillColor {:hex palette.bg :alpha 0.97}
                   :strokeColor {:hex palette.border}
                   :strokeWidth 1
                   :roundedRectRadii {:xRadius 10 :yRadius 10}}
                  {:type :text
                   :text (styled title :heading)
                   :frame {:x pad-x
                           :y pad-y
                           :w (- w (* 2 pad-x))
                           :h (+ line-height 2)}}
                  {:type :rectangle
                   :action :fill
                   :fillColor {:hex palette.border}
                   :frame {:x pad-x
                           :y (+ pad-y line-height 3)
                           :w (- w (* 2 pad-x))
                           :h 1}}]]
    (doseq [i
            (range page-size)
            :let
            [index (+ top i) row (. rows index) y (+ body-y (* i line-height))]
            :when
            row]
           (when (= index matched)
             (conj! elements
                    {:type :rectangle
                     :action :fill
                     :fillColor {:hex palette.match}
                     :frame {:x (- pad-x 4)
                             : y
                             :w (- w (* 2 pad-x) -8)
                             :h line-height}}))
           (conj! elements
                  {:type :text
                   :text (styled-row row)
                   :frame {:x pad-x
                           : y
                           :w (- w (* 2 pad-x))
                           :h (+ line-height 2)}}))
    (let [y (- h line-height 10)]
      (conj! elements {:type :rectangle
                       :action :fill
                       :fillColor {:hex palette.mode-line}
                       :roundedRectRadii {:xRadius 10 :yRadius 10}
                       :frame {:x 1
                               :y (- y 4)
                               :w (- w 2)
                               :h (+ line-height 13)}})
      (conj! elements {:type :text
                       :text (mode-line)
                       :frame {:x pad-x
                               : y
                               :w (- w (* 2 pad-x))
                               :h (+ line-height 2)}}))
    (: canvas :replaceElements elements)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn close []
  (when-let [{: tap : canvas} (deref hud)] (: tap :stop) (release canvas)
            (reset! hud nil)))

(fn scroll-to [top]
  (swap! hud assoc :top (math.max 1 (math.min (max-top) top)))
  (render))

(fn scroll [n]
  (scroll-to (+ (. (deref hud) :top) n)))

(fn page [n]
  (scroll (* n (math.max 1 (- (. (deref hud) :page) 1)))))

(fn half-page [n]
  (scroll (* n (math.max 1 (// (. (deref hud) :page) 2)))))

(fn text []
  (table.concat (map plain (. (deref hud) :lines)) "\n"))

(fn copy []
  (hs.pasteboard.setContents (text))
  (minibuffer.message (.. "Copied " (length (. (deref hud) :lines)) " lines")))

(fn elisp-string [s]
  (.. "\"" (: (s:gsub "\\" "\\\\") :gsub "\"" "\\\"") "\""))

(fn focus-emacs []
  (when-let [app (hs.application.get :org.gnu.Emacs)] (: app :activate)))

(fn emacsclient [args]
  (let [emacs (require :emacs)]
    (emacs.emacsclient args)
    (focus-emacs)))

(fn open-in-emacs []
  "Show the text in an Emacs special-mode buffer and focus it."
  (let [path (os.tmpname)
        file (io.open path :w)]
    (: file :write (text) "\n")
    (: file :close)
    (emacsclient [:-r
                  :-n
                  :-e
                  (string.format "(let ((buf (get-buffer-create %s)))
          (with-current-buffer buf
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert-file-contents %s)
              (special-mode)
              (setq header-line-format %s)
              (goto-char (point-min))))
          (delete-file %s)
          (pop-to-buffer buf)
          (select-frame-set-input-focus (selected-frame)))"
                                 (elisp-string buffer-name) (elisp-string path)
                                 (elisp-string (. (deref hud) :title))
                                 (elisp-string path))])
    (close)))

(fn visit-source []
  (if-let [{: file : line} (. (deref hud) :source)]
          (do
            (emacsclient [:-r :-n (.. "+" (or line 1)) file])
            (close)) (minibuffer.message "No source for this help")))

(fn search-from [start dir]
  (let [{: rows :query wanted : top :page page-size} (deref hud)
        query (wanted:lower)
        found (loop [i start]
                    (when (<= 1 i (length rows))
                      (if (: (: (plain (. rows i)) :lower) :find query 1 true)
                          i
                          (recur (+ i dir)))))]
    (if found
        (do
          (swap! hud assoc :match found)
          (when (or (< found top) (>= found (+ top page-size)))
            (swap! hud assoc :top (math.max 1 (math.min (max-top) (- found 2)))))
          (render))
        (minibuffer.message (.. "Search failed: " wanted)))))

(fn next-match [dir]
  (let [{: query :match matched : top} (deref hud)]
    (if (not query)
        (minibuffer.message "No previous search")
        (search-from (+ (or matched (- top dir)) dir) dir))))

(fn read-search []
  (let [tap (. (deref hud) :tap)
        ;; The tap tells whether this help is still the one shown.
        current? #(= (?. (deref hud) :tap) tap)
        resume #(hs.timer.doAfter 0 #(when (current?) (: tap :start)))]
    (: tap :stop)
    (minibuffer.completing-read "Search: " []
                                {:on-accept (fn [_ input]
                                              (resume)
                                              (when (and (current?) input
                                                         (not= input ""))
                                                (swap! hud assoc :query input
                                                       :match nil)
                                                (search-from (. (deref hud)
                                                                :top)
                                                             1)))
                                 :on-cancel resume})))

(fn key-help []
  (minibuffer.message (.. "j/k line  SPC/b page  d/u half  g/G top/bottom  / n N search  "
                          "M-w copy  o Emacs  s source  q quit")
                      6))

(local commands (let [t {}
                      bind (fn [keys f] (doseq [k keys] (tset t k f)))]
                  (bind [:j :C-n :<down> :RET] #(scroll 1))
                  (bind [:k :C-p :<up>] #(scroll -1))
                  (bind [:SPC :f :C-v :<pagedown>] #(page 1))
                  (bind [:b :DEL :M-v :<pageup>] #(page -1))
                  (bind [:d] #(half-page 1))
                  (bind [:u] #(half-page -1))
                  (bind [:g "<" :M-< :<home>] #(scroll-to 1))
                  (bind [:G ">" :M-> :<end>] #(scroll-to (max-top)))
                  (bind [:q :ESC :C-g] close)
                  (bind [:M-w] copy)
                  (bind [:o] open-in-emacs)
                  (bind [:s] visit-source)
                  (bind ["/"] read-search)
                  (bind [:n] #(next-match 1))
                  (bind [:N] #(next-match -1))
                  (bind ["?"] key-help)
                  t))

(fn key-of [event]
  (let [flags (: event :getFlags)
        chars (: event :getCharacters)]
    (if (and (not flags.ctrl) (not flags.alt) (not flags.cmd) chars
             (= (width chars) 1) (chars:match "^%g$"))
        chars
        (hotkeys.event-chord event))))

(fn on-key [event]
  (if (. (: event :getFlags) :cmd)
      (do
        (close) false)
      (do
        (when-let [f (. commands (key-of event))] (f))
        true)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entry point
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn show [opts]
  "
  Show help OPTS {:title str :lines [line ...] :source {:file :line}?
  :at-end bool?}, or a plain string, in the viewer. :source enables `s` to
  visit it in Emacs; :at-end starts at the bottom, like *Messages*.
  "
  (close)
  (let [opts (if (string? opts) {:lines [opts]} opts)
        frame (: (or (hs.screen.mainScreen) (hs.screen.primaryScreen)) :frame)
        cw (which-key.char-width)
        cols (math.min max-cols
                       (math.floor (/ (- (* frame.w 0.9) (* 2 pad-x)) cw)))
        w (+ (* cols cw) (* 2 pad-x))
        ;; Leave room at the bottom for the echo area.
        max-h (- (* frame.h 0.92) (* 3 line-height) (* 2 pad-y))
        chrome (+ pad-y line-height 8 line-height 24)
        lines (expand (or opts.lines []))
        rows (reduce (fn [acc line] (reduce conj! acc (wrap line cols))) []
                     lines)
        page-size (math.max 1
                            (math.min (length rows)
                                      (math.floor (/ (- max-h chrome)
                                                     line-height))))
        h (+ chrome (* page-size line-height))
        rect {:x (+ frame.x (/ (- frame.w w) 2))
              :y (+ frame.y (math.max 0 (/ (- max-h h) 2)) (* frame.h 0.03))
              : w
              : h}
        canvas (doto (hs.canvas.new rect)
                 (: :level hs.canvas.windowLevels.overlay)
                 (: :behavior [:canJoinAllSpaces :stationary]))]
    (reset! hud
            {: canvas
             : lines
             : rows
             :page page-size
             : cols
             : w
             : h
             :top (if opts.at-end
                      (math.max 1 (+ (- (length rows) page-size) 1))
                      1)
             :title (or opts.title :Help)
             :source opts.source
             :tap (hs.eventtap.new [hs.eventtap.event.types.keyDown] on-key)})
    (render)
    (: canvas :show)
    (: (. (deref hud) :tap) :start)
    nil))

{: show
 : close
 :showing (fn [] (some? (deref hud)))
 :current (fn [] (deref hud))}
