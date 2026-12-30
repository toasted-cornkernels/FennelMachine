"
Emacs which-key style display for modal menus: a full-width panel along the
bottom of the screen listing `key : command` entries column by column, with an
echo line such as `SPC w-` underneath.
"

(require-macros :lib.clojure)
(local {: palette} (require :lib.theme))
(local modeline (require :lib.modeline))
(local {: atom
        : deref
        : reset!
        : map
        : filter
        : concat
        : reduce
        : reduce-kv
        : keep
        : keep-indexed
        : find-first
        : includes?
        : partition-all
        : range
        : count
        : boolean
        : inc} (require :lib.core))

(local str (require :lib.string))
(local {: release} (require :lib.canvas))

(local font-size 18)
(local min-rows 6)
(local column-gap "  ")
(local separator " : ")
;; Emacs with spacious-padding: a 15 pt frame border, 8 pt fringes and
;; `line-spacing' 0.1 (2 pt on 21 pt lines).
(local frame-border 15)
(local fringe-width 8)
(local line-spacing 2)
(local pad-x (+ frame-border fringe-width))
(local pad-y frame-border)

(local font-name
       (let [preferred :D2CodingLigatureNF
             names (hs.styledtext.fontNames)]
         (if (hs.fnutils.contains names preferred) preferred :Menlo)))

(local canvas (atom nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local named-keys {:space :SPC
                   :tab :TAB
                   :return :RET
                   :escape :ESC
                   :delete :DEL
                   :left :<left>
                   :right :<right>
                   :up :<up>
                   :down :<down>})

(local mod-prefixes [[:ctrl :C-] [:alt :M-] [:shift :S-] [:cmd :s-]])

(fn has? [mods x]
  (includes? mods x))

(local shifted-symbols {";" ":"
                        :/ "?"
                        "'" "\""
                        "," "<"
                        :. ">"
                        "[" "{"
                        "]" "}"
                        := "+"
                        :- "_"
                        "`" "~"
                        "\\" "|"
                        :1 "!"
                        :2 "@"
                        :3 "#"
                        :4 "$"
                        :5 "%"
                        :6 "^"
                        :7 "&"
                        :8 "*"
                        :9 "("
                        :0 ")"})

(fn emacs-key [mods key]
  "Render a binding the way Emacs does: s-h for Cmd-h, H for Shift-h, : for
  Shift-; (US layout), SPC."
  (let [key (tostring key)
        base (or (. named-keys (string.lower key)) key)
        shifted (when (has? mods :shift)
                  (if (base:match "^%a$") (base:upper) (. shifted-symbols base)))
        base (or shifted base)]
    (.. (str.join (keep (fn [[mod prefix]]
                          (when (and (has? mods mod)
                                     (not (and shifted (= mod :shift))))
                            prefix)) mod-prefixes)) base)))

(fn mod-rank [mods]
  (reduce-kv (fn [rank i [mod]]
               (if (and (has? mods mod) (not= mod :shift)) (+ rank (inc i))
                   rank)) 0 mod-prefixes))

(fn item->entry [item]
  (let [prefix? (or item.items item.menu-fn)
        title (or item.title "")
        desc (if prefix? (if (= (title:sub 1 1) "+") title (.. "+" title))
                 item.command item.command (not= title "") title
                 (= (type item.action) :string)
                 (or (item.action:match ":(.+)$") item.action) :lambda)]
    {:key (emacs-key item.mods item.key)
     :base (tostring item.key)
     :rank (mod-rank item.mods)
     :prefix? (boolean prefix?)
     : desc}))

(fn bound? [item]
  (and item.key (not= item.key "") (or item.action item.items item.menu-fn)))

(fn entry< [a b]
  "Commands before prefixes, then plain keys before modified ones, then by key
  with lowercase letters ahead of uppercase as which-key orders them."
  (let [order (fn [e]
                (let [b e.key]
                  (if (> (utf8.len b) 1) (.. :0 b)
                      (b:match "%u") (.. :3 (b:lower))
                      (.. :2 b))))]
    (if (not= a.prefix? b.prefix?) (not a.prefix?)
        (not= a.rank b.rank) (< a.rank b.rank)
        (< (order a) (order b)))))

(fn menu-entries [menu]
  (doto (map item->entry (filter bound? (or menu.items [])))
    (table.sort entry<)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Layout
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn width [s] (or (utf8.len s) (length s)))

(fn column-of [entries]
  (let [widest (fn [k]
                 (reduce (fn [w e]
                           (math.max w (width (. e k))))
                         0 entries))]
    {: entries :key-w (widest :key) :desc-w (widest :desc)}))

(fn split-columns [entries rows]
  (map column-of (partition-all rows entries)))

(fn total-width [columns]
  (reduce-kv (fn [w i c]
               (+ w c.key-w (width separator) c.desc-w
                  (if (> i 0) (width column-gap) 0))) 0 columns))

(fn layout [entries max-chars]
  "Fill columns top to bottom, adding rows until everything fits the width."
  (let [n (length entries)]
    (loop [rows (math.max 1 (math.min n min-rows))]
          (let [columns (split-columns entries rows)]
            (if (and (> (total-width columns) max-chars) (< rows n))
                (recur (+ rows 1))
                {: rows : columns})))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Rendering
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn styled [s color]
  (hs.styledtext.new s
                     {:font {:name font-name :size font-size}
                      :color {:hex color}
                      :paragraphStyle {:lineSpacing line-spacing}}))

(fn pad-left [s w]
  (.. (string.rep " " (- w (width s))) s))

(fn pad-right [s w]
  (.. s (string.rep " " (- w (width s)))))

(local char-width-points (/ (. (hs.drawing.getTextDrawingSize (string.rep :M
                                                                          100)
                                                              {:font font-name
                                                               :size font-size})
                               :w) 100))

(fn char-width [] char-width-points)

(fn bottom-frame [screen]
  "SCREEN's usable frame stretched over the Dock: from below the menu bar to
  the screen's bottom and sides. Overlays at the bottom, drawn at the overlay
  level, then cover a visible Dock instead of sitting above it."
  (let [usable (screen:frame)
        full (screen:fullFrame)]
    {:x full.x :y usable.y :w full.w :h (- (+ full.y full.h) usable.y)}))

(fn cell [entry column last?]
  "Styled text for one entry; trailing padding is omitted in the last column."
  (if entry
      (.. (styled (pad-left entry.key column.key-w) palette.key)
          (styled separator palette.dim)
          (styled (if last? entry.desc (pad-right entry.desc column.desc-w))
                  (if entry.prefix? palette.prefix palette.fg)))
      (styled (if last?
                  ""
                  (string.rep " "
                              (+ column.key-w (width separator) column.desc-w)))
              palette.fg)))

(fn render [{: rows : columns} echo]
  (let [row (fn [text r]
              (.. (reduce-kv (fn [text i column]
                               (.. (if (> i 0)
                                       (.. text (styled column-gap palette.fg))
                                       text)
                                   (cell (. column.entries r) column
                                         (= (inc i) (length columns)))))
                             text columns)
                  (styled "\n" palette.fg)))]
    (.. (reduce row (styled "" palette.fg) (range 1 (inc rows)))
        (styled "\n" palette.fg)
        ;; Zero-width non-joiners keep the font's programming ligatures out of
        ;; key paths, or e.g. `s-<-` (Cmd-Shift-,) reads as an arrow.
        (styled (echo.path:gsub utf8.charpattern "%0‌") palette.fg)
        (styled (.. " " echo.label "  [C-g back, ESC quit]") palette.dim))))

(fn echo-for [menu history]
  "The echo line, e.g. `SPC w-` followed by the current keymap's name."
  (let [keys (keep-indexed (fn [i m]
                             (let [key (or m.leader-key m.key)]
                               (when (and (> i 0) key)
                                 (emacs-key (or m.leader-mods m.mods) key))))
                           history)
        header (find-first #(= $1.key "") menu.items)
        label (if (<= (count history) 1) (or menu.key :Global) header
                  header.title
                  (let [t (or menu.title "")]
                    (if (= (t:sub 1 1) "+") (t:sub 2) t)))]
    {:path (.. (str.join " " (concat (if (?. history 2 :local-leader?) []
                                         [:SPC])
                                     keys)) "-")
     : label}))

(fn hide []
  "Hide the panel and the modeline. The canvas is deleted, not kept: a
  long-lived canvas can be dropped by the window server (e.g. across sleep)
  while still reporting itself as showing, so each menu gets a fresh one."
  (release (deref canvas))
  (reset! canvas nil)
  (modeline.hide))

(fn show [menu history]
  "Show MENU (a lib.modal menu) at the bottom of the screen with the focused
  window. HISTORY is the modal menu history, used for the `SPC w-` echo line."
  (let [screen (or (hs.screen.mainScreen) (hs.screen.primaryScreen))
        frame (bottom-frame screen)
        max-chars (math.floor (/ (- frame.w (* 2 pad-x)) (char-width)))
        text (render (layout (menu-entries menu) max-chars)
                     (echo-for menu history))
        size (hs.drawing.getTextDrawingSize text)
        h (+ (math.ceil size.h) (* 2 pad-y))
        canvas-frame {:x frame.x :y (- (+ frame.y frame.h) h) :w frame.w : h}
        c (or (deref canvas) (hs.canvas.new canvas-frame))
        elements [{:type :rectangle :action :fill :fillColor {:hex palette.bg}}
                  {:type :rectangle
                   :action :fill
                   ;; spacious-padding's subtle overline under the modeline
                   :fillColor {:hex (if (modeline.enabled?)
                                        palette.mode-line-fg
                                        palette.border)}
                   :frame {:x 0 :y 0 :w frame.w :h 1}}
                  {:type :text
                   : text
                   :frame {:x pad-x
                           :y pad-y
                           :w (- frame.w (* 2 pad-x))
                           :h (+ size.h 4)}}]]
    (doto c
      (: :level hs.canvas.windowLevels.overlay)
      (: :behavior [:canJoinAllSpaces :stationary])
      (: :frame canvas-frame)
      (: :replaceElements elements)
      (: :show))
    (reset! canvas c)
    (modeline.show canvas-frame)))

{: show
 : hide
 :current (fn [] (deref canvas))
 : menu-entries
 : emacs-key
 : palette
 : font-name
 : font-size
 : pad-x
 : pad-y
 : line-spacing
 : char-width
 : bottom-frame}
