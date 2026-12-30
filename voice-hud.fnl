;; Recording HUD for voice.fnl: what's happening (starting, listening, paused,
;; ended at the length limit, transcribing), the language, the time so far, a live
;; microphone level meter and how to stop; for live dictation, the text so far
;; with the words still being settled dimmed. Bottom centre, so it stays clear
;; of the Now Playing HUD.

(require-macros :lib.clojure)
(local {: atom
        : deref
        : reset!
        : swap!
        : assoc
        : dissoc
        : conj
        : take-last
        : map
        : mapcat
        : partition-by
        : subvec
        : reduce
        : concat} (require :lib.core))

(local {: palette : font-name} (require :lib.which-key))
(local {: release} (require :lib.canvas))

(local width 420)
(local base-height 76)
(local live-height 48)

; two lines of live text
(local live-units 96)

; how much of the live text fits: a CJK character is 2
(local bottom-margin 120)
(local pad 14)
(local bar-count 28)
(local bar-w 4)
(local bar-gap 2)
(local meter-w (- (* bar-count (+ bar-w bar-gap)) bar-gap))
(local floor-db -60)
;; Only digital silence: a real microphone's noise floor sits well above this.
(local silence-db -90)

(local hud (atom {}))

(local resume-phrases {:en "“resume dictation”"
                       :ko "“받아쓰기 계속”"
                       :ja "「音声入力再開」"})

(fn text [str size color alignment]
  (hs.styledtext.new (or str "")
                     {:font {:name font-name : size}
                      :color {:hex color}
                      :paragraphStyle {:lineBreak :truncateTail
                                       :alignment (or alignment :left)}}))

(fn clock [seconds]
  (let [s (math.floor (or seconds 0))]
    (string.format "%d:%02d" (math.floor (/ s 60)) (% s 60))))

(fn silent? []
  "Whether the microphone has delivered nothing but zeros for a second and a
half of listening: macOS withholding it, or a muted input."
  (let [{: phase : listening-since : heard?} (deref hud)]
    (and (= phase :listening) (> (- (hs.timer.secondsSinceEpoch)
                                    listening-since)
                                 1.5)
         (not heard?))))

(fn meter []
  (let [{: levels : phase} (deref hud)
        x0 (- width pad meter-w)
        mid (/ base-height 2)
        n (length levels)]
    (fcollect [i 1 bar-count]
      (let [db (or (. levels (+ (- n bar-count) i)) floor-db)
            fraction (math.max 0.06
                               (math.min 1 (/ (- db floor-db) (- floor-db))))
            h (* fraction (- base-height (* 2 pad) 8))]
        {:type :rectangle
         :action :fill
         :fillColor {:hex (if (= phase :listening) palette.key palette.border)}
         :roundedRectRadii {:xRadius 2 :yRadius 2}
         :frame {:x (+ x0 (* (- i 1) (+ bar-w bar-gap)))
                 :y (- mid (/ h 2))
                 :w bar-w
                 : h}}))))

(fn live-tail [committed preview]
  "The end of the live text, as much as fits: COMMITTED, then PREVIEW dimmed."
  (let [chars (mapcat (fn [[str color]]
                        (icollect [_ c (utf8.codes (: (or str "") :gsub "\n+"
                                                      " ↵ "))]
                          [c color]))
                      [[committed palette.fg] [preview palette.dim]])
        from (loop [from (+ (length chars) 1) units 0]
                   (if (and (> from 1) (< units live-units))
                       (recur (- from 1)
                              (+ units
                                 (if (>= (. chars (- from 1) 1) 4352)
                                     2
                                     1)))
                       from))]
    (reduce (fn [out run]
              (.. out
                  (hs.styledtext.new (table.concat (map (fn [[c]] (utf8.char c))
                                                        run))
                                     {:font {:name font-name :size 14}
                                      :color {:hex (. run 1 2)}
                                      :paragraphStyle {:lineBreak :wordWrap}})))
            (text (if (> from 1) "…" "") 14 palette.dim)
            (partition-by (fn [[_ color]] color) (subvec chars (- from 1))))))

(fn hide []
  "Hide the recording HUD."
  (let [{: timer : canvas} (deref hud)]
    (when timer (timer:stop))
    (release canvas)
    (swap! hud dissoc :timer :canvas)
    nil))

(fn render []
  ;; Whoever transcribes hides it when done; this is only in case they can't.
  (let [{: canvas : stopped-at} (deref hud)]
    (when (and canvas stopped-at (> (- (hs.timer.secondsSinceEpoch) stopped-at)
                                    310))
      (hide)))
  (when (. (deref hud) :canvas)
    (let [{: canvas
           : phase
           : language
           : hint
           : cancel-hint
           : started-at
           : stopped-at
           : live?
           : live-text
           : live-preview} (deref hud)
          now (hs.timer.secondsSinceEpoch) ;; The dot breathes while listening.
          pulse (if (= phase :listening)
                    (+ 0.55 (* 0.45 (math.abs (math.sin (* now 3)))))
                    1)
          [title color] (if (silent?) ["Mic is silent" palette.warning]
                            (= phase :starting) ["Starting…" palette.dim]
                            (= phase :ended)
                            ["Time limit reached" palette.warning]
                            (= phase :paused) [:Paused palette.warning]
                            (= phase :transcribing)
                            ["Transcribing…" palette.prefix]
                            [(.. "Listening · " (or language ""))
                             palette.error])
          elapsed (clock (- (or stopped-at now) started-at))
          text-w (- width pad 18 12 meter-w pad)
          elements [{:type :rectangle
                     :action :fill
                     :fillColor {:hex palette.bg :alpha 0.97}
                     :strokeColor {:hex palette.border}
                     :strokeWidth 1
                     :roundedRectRadii {:xRadius 10 :yRadius 10}}
                    {:type :circle
                     :action :fill
                     :fillColor {:hex color :alpha pulse}
                     :center {:x (+ pad 7) :y (+ pad 12)}
                     :radius 6}
                    {:type :text
                     :text (text title 17 color)
                     :frame {:x (+ pad 20) :y pad :w (- text-w 50) :h 24}}
                    {:type :text
                     :text (text elapsed 15 palette.dim :right)
                     :frame {:x (+ pad 20 (- text-w 50))
                             :y (+ pad 2)
                             :w 50
                             :h 22}}
                    {:type :text
                     :text (text (if (= phase :transcribing)
                                     (or cancel-hint "")
                                     (= phase :paused)
                                     (.. "say "
                                         (or (. resume-phrases language)
                                             (. resume-phrases :en))
                                         " to go on")
                                     hint) 13
                                 palette.dim)
                     :frame {:x (+ pad 20) :y (+ pad 28) :w text-w :h 20}}]
          live-elements (if live?
                            [{:type :text
                              :text (if (and (= (or live-text "") "")
                                             (= (or live-preview "") ""))
                                        (text "…" 14 palette.dim)
                                        (live-tail live-text live-preview))
                              :frame {:x pad
                                      :y (- base-height 6)
                                      :w (- width (* 2 pad))
                                      :h (- live-height 4)}}]
                            [])]
      (canvas:replaceElements (concat elements live-elements (meter))))))

(fn show [{: language : hint : cancel-hint : live}]
  "Show the HUD for a recording that's starting, in LANGUAGE. HINT says how to
stop; CANCEL-HINT, if any, how to cancel while transcribing; LIVE, whether to
make room for the text as it's said. Clicks go through to the windows below."
  (hide)
  (let [frame (: (hs.screen.mainScreen) :frame)
        now (hs.timer.secondsSinceEpoch)
        height (if live (+ base-height live-height) base-height)
        canvas (doto (hs.canvas.new {:x (+ frame.x (/ (- frame.w width) 2))
                                     :y (- (+ frame.y frame.h) height
                                           bottom-margin)
                                     :w width
                                     :h height})
                 (: :level hs.canvas.windowLevels.overlay)
                 (: :behavior [:canJoinAllSpaces :transient]))]
    (reset! hud {:live? live
                 :live-text ""
                 :live-preview ""
                 :phase :starting
                 : language
                 :hint (or hint "")
                 : cancel-hint
                 :levels []
                 :heard? false
                 :started-at now
                 :listening-since now
                 : canvas})
    (render)
    (canvas:show)
    (swap! hud assoc :timer (hs.timer.doEvery 0.1 render))
    nil))

(fn set-phase [phase]
  "Move the HUD to PHASE: :listening, :paused (by a spoken \"pause
dictation\"), :ended (the recording stopped by itself) or :transcribing."
  (let [{: canvas :phase was} (deref hud)]
    (when canvas
      (when (and (= phase :listening) (not= was :listening))
        (swap! hud assoc :listening-since (hs.timer.secondsSinceEpoch)))
      (when (or (= phase :ended)
                (and (= phase :transcribing) (not= was :ended)))
        (swap! hud assoc :stopped-at (hs.timer.secondsSinceEpoch)))
      (swap! hud assoc :phase phase)
      (render))))

(fn done []
  "Hide the HUD if it's showing a transcription, not a newer recording."
  (when (= (. (deref hud) :phase) :transcribing)
    (hide)))

(fn live [committed preview]
  "Show the live text: COMMITTED, then PREVIEW, the words not settled yet."
  (when (. (deref hud) :canvas)
    (swap! hud assoc :live-text committed :live-preview preview)
    nil))

(fn level [db]
  "Add a microphone level reading, in dBFS (-math.huge for silence)."
  (let [{: canvas : levels} (deref hud)]
    (when canvas
      (when (> db silence-db) (swap! hud assoc :heard? true))
      (swap! hud assoc :levels (take-last bar-count (conj levels db)))
      nil)))

{: show : hide : done : set-phase : level : live}
