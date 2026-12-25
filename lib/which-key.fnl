"
Emacs which-key style display for modal menus: a full-width panel along the
bottom of the screen listing `key : command` entries column by column, with an
echo line such as `SPC w-` underneath.
"
(require-macros :lib.clojure)
(ns lib.which-key
  (:require ;; The current theme's colours (lib/theme.fnl), shared by every panel and
            ;; HUD.
            [lib.theme :refer [palette]]
            [lib.core :refer [atom deref reset! map filter concat reduce reduce-kv
                              keep keep-indexed find-first includes? partition-all
                              range count boolean inc]]
            [lib.string :as str]))

(def font-size 18)
(def min-rows 6)
(def column-gap "  ")
(def separator " : ")
(def pad-x 14)
(def pad-y 8)

(def font-name
       (let [preferred :D2CodingLigatureNF
             names (hs.styledtext.fontNames)]
         (if (hs.fnutils.contains names preferred) preferred :Menlo)))

(def canvas (atom nil))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def named-keys {:space "SPC" :tab "TAB" :return "RET" :escape "ESC"
                   :delete "DEL" :left "<left>" :right "<right>"
                   :up "<up>" :down "<down>"})

(def mod-prefixes [[:ctrl "C-"] [:alt "M-"] [:shift "S-"] [:cmd "s-"]])

(defn has? [mods x]
  (includes? mods x))

(def shifted-symbols {";" ":" "/" "?" "'" "\"" "," "<" "." ">" "[" "{" "]" "}"
                        "=" "+" "-" "_" "`" "~" "\\" "|" :1 "!" :2 "@" :3 "#"
                        :4 "$" :5 "%" :6 "^" :7 "&" :8 "*" :9 "(" :0 ")"})

(defn emacs-key
  "Render a binding the way Emacs does: s-h for Cmd-h, H for Shift-h, : for
  Shift-; (US layout), SPC."
  [mods key]
  (let [key (tostring key)
        base (or (. named-keys (string.lower key)) key)
        shifted (when (has? mods :shift)
                  (if (base:match "^%a$") (base:upper) (. shifted-symbols base)))
        base (or shifted base)]
    (.. (str.join (keep (fn [[mod prefix]]
                          (when (and (has? mods mod)
                                     (not (and shifted (= mod :shift))))
                            prefix))
                        mod-prefixes))
        base)))

(defn mod-rank [mods]
  (reduce-kv (fn [rank i [mod]]
               (if (and (has? mods mod) (not= mod :shift)) (+ rank (inc i)) rank))
             0
             mod-prefixes))

(defn item->entry
  [item]
  (let [prefix? (or item.items item.menu-fn)
        title (or item.title "")
        desc (cond prefix? (if (= (title:sub 1 1) "+") title (.. "+" title))
                   item.command item.command
                   (not= title "") title
                   (= (type item.action) :string) (or (item.action:match ":(.+)$")
                                                      item.action)
                   :else "lambda")]
    {:key (emacs-key item.mods item.key)
     :base (tostring item.key)
     :rank (mod-rank item.mods)
     :prefix? (boolean prefix?)
     : desc}))

(defn bound? [item]
  (and item.key (not= item.key "")
       (or item.action item.items item.menu-fn)))

(defn entry<
  "Commands before prefixes, then plain keys before modified ones, then by key
  with lowercase letters ahead of uppercase as which-key orders them."
  [a b]
  (let [order (fn [e]
                (let [b e.key]
                  (cond (> (utf8.len b) 1) (.. "0" b)
                        (b:match "%u") (.. "3" (b:lower))
                        :else (.. "2" b))))]
    (cond (not= a.prefix? b.prefix?) (not a.prefix?)
          (not= a.rank b.rank) (< a.rank b.rank)
          :else (< (order a) (order b)))))

(defn menu-entries
  [menu]
  (doto (map item->entry (filter bound? (or menu.items [])))
    (table.sort entry<)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Layout
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn width [s] (or (utf8.len s) (length s)))

(defn column-of [entries]
  (let [widest (fn [k] (reduce (fn [w e] (math.max w (width (. e k)))) 0 entries))]
    {: entries
     :key-w (widest :key)
     :desc-w (widest :desc)}))

(defn split-columns
  [entries rows]
  (map column-of (partition-all rows entries)))

(defn total-width
  [columns]
  (reduce-kv (fn [w i c]
               (+ w c.key-w (width separator) c.desc-w
                  (if (> i 0) (width column-gap) 0)))
             0
             columns))

(defn layout
  "Fill columns top to bottom, adding rows until everything fits the width."
  [entries max-chars]
  (let [n (length entries)]
    (loop [rows (math.max 1 (math.min n min-rows))]
      (let [columns (split-columns entries rows)]
        (if (and (> (total-width columns) max-chars) (< rows n))
            (recur (+ rows 1))
            {: rows : columns})))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Rendering
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn styled [s color]
  (hs.styledtext.new s {:font {:name font-name :size font-size}
                        :color {:hex color}}))

(defn pad-left [s w] (.. (string.rep " " (- w (width s))) s))
(defn pad-right [s w] (.. s (string.rep " " (- w (width s)))))

(defn char-width []
  (/ (. (hs.drawing.getTextDrawingSize (string.rep "M" 100)
                                       {:font font-name :size font-size})
        :w)
     100))

(defn bottom-frame
  "SCREEN's usable frame stretched over the Dock: from below the menu bar to
  the screen's bottom and sides. Overlays at the bottom, drawn at the overlay
  level, then cover a visible Dock instead of sitting above it."
  [screen]
  (let [usable (screen:frame)
        full (screen:fullFrame)]
    {:x full.x :y usable.y :w full.w :h (- (+ full.y full.h) usable.y)}))

(defn cell
  "Styled text for one entry; trailing padding is omitted in the last column."
  [entry column last?]
  (if entry
      (.. (styled (pad-left entry.key column.key-w) palette.key)
          (styled separator palette.dim)
          (styled (if last? entry.desc (pad-right entry.desc column.desc-w))
                  (if entry.prefix? palette.prefix palette.fg)))
      (styled (if last? ""
                  (string.rep " " (+ column.key-w (width separator) column.desc-w)))
              palette.fg)))

(defn render
  [{: rows : columns} echo]
  (let [row (fn [text r]
              (.. (reduce-kv (fn [text i column]
                               (.. (if (> i 0)
                                       (.. text (styled column-gap palette.fg))
                                       text)
                                   (cell (. column.entries r) column
                                         (= (inc i) (length columns)))))
                             text
                             columns)
                  (styled "\n" palette.fg)))]
    (.. (reduce row (styled "" palette.fg) (range 1 (inc rows)))
        (styled "\n" palette.fg)
        ;; Zero-width non-joiners keep the font's programming ligatures out of
        ;; key paths, or e.g. `s-<-` (Cmd-Shift-,) reads as an arrow.
        (styled (echo.path:gsub utf8.charpattern "%0\u{200C}") palette.fg)
        (styled (.. " " echo.label "  [C-g back, ESC quit]") palette.dim))))

(defn echo-for
  "The echo line, e.g. `SPC w-` followed by the current keymap's name."
  [menu history]
  (let [keys (keep-indexed (fn [i m]
                             (let [key (or m.leader-key m.key)]
                               (when (and (> i 0) key)
                                 (emacs-key (or m.leader-mods m.mods) key))))
                           history)
        header (find-first #(= $1.key "") menu.items)
        label (cond (<= (count history) 1) (or menu.key "Global")
                    header header.title
                    :else (let [t (or menu.title "")]
                            (if (= (t:sub 1 1) "+") (t:sub 2) t)))]
    {:path (.. (str.join " " (concat (if (?. history 2 :local-leader?) [] ["SPC"])
                                     keys))
               "-")
     : label}))

(defn hide
  []
  (when-let [c (deref canvas)]
    (c:delete)
    (reset! canvas nil)))

(defn show
  "Show MENU (a lib.modal menu) at the bottom of the screen with the focused
  window. HISTORY is the modal menu history, used for the `SPC w-` echo line."
  [menu history]
  (hide)
  (let [screen (or (hs.screen.mainScreen) (hs.screen.primaryScreen))
        frame (bottom-frame screen)
        max-chars (math.floor (/ (- frame.w (* 2 pad-x)) (char-width)))
        text (render (layout (menu-entries menu) max-chars)
                     (echo-for menu history))
        size (hs.drawing.getTextDrawingSize text)
        h (+ (math.ceil size.h) (* 2 pad-y))
        c (hs.canvas.new {:x frame.x :y (- (+ frame.y frame.h) h)
                          :w frame.w :h h})]
    (doto c
      (: :level hs.canvas.windowLevels.overlay)
      (: :behavior [:canJoinAllSpaces :stationary])
      (: :appendElements
         [{:type :rectangle :action :fill :fillColor {:hex palette.bg}}
          {:type :rectangle :action :fill :fillColor {:hex palette.border}
           :frame {:x 0 :y 0 :w frame.w :h 1}}
          {:type :text :text text
           :frame {:x pad-x :y pad-y :w (- frame.w (* 2 pad-x)) :h (+ size.h 4)}}])
      (: :show))
    (reset! canvas c)))

{: show
 : hide
 :current (fn [] (deref canvas))
 : menu-entries
 : emacs-key
 : palette
 : font-name
 : font-size
 : char-width
 : bottom-frame}
