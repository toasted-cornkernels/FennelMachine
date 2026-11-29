"
What a spoken hint pick says, in English, Korean and Japanese: \"12\", \"right
click 23\", \"12번 클릭\", \"右クリック23番\", \"click Downloads\" or \"cancel\".
\"stop dictation\" stops listening, leaving the hints up to type; \"switch to
Korean\", \"일본어로 전환\", \"英語に切り替え\"... set the language listened for.
A language's name alone is only a name: it means too much else.
Pure: hints.fnl does the listening and the clicking.
"

;; Longer phrases first, so \"right click\" isn't taken for \"click\".
(local action-phrases
       [[:right ["right click" "right-click" "write click" "오른쪽 클릭" "오른쪽클릭"
                 "우클릭" "우 클릭" "右クリック"]]
        [:double ["double click" "double-click" "더블 클릭" "더블클릭" "두 번 클릭"
                  "두번 클릭" "ダブルクリック" "ダブル クリック"]]
        [:hold ["press and hold" "long press" "길게 눌러" "길게 누르기" "長押し"]]
        [:hover ["hover over" "hover on" "hover" "move to" "point at" "point to"
                 "마우스를 올려" "마우스 올려" "호버" "マウスを乗せて" "マウスを乗せ"
                 "ホバー"]]
        [:click ["click on" "click" "tap on" "tap" "press" "open" "select"
                 "클릭" "눌러" "선택" "クリック" "押して" "タップ" "選択"]]])

(local cancel-phrases
       {"cancel" true "never mind" true "nevermind" true "stop" true "exit" true
        "quit" true "취소" true "그만" true "닫기" true "キャンセル" true "やめて" true
        "やめる" true "中止" true "閉じて" true
        ;; 취소, written as English when its language isn't told
        "chiso" true "cheeso" true "cheesaw" true "chwiso" true "chiseo" true
        "chisel" true})

;; Stop listening, but keep the hints: a phrase the text is, or ends with.
(local stop-phrases ["stop dictation" "stop listening" "stop voice" "voice off"
                     "받아쓰기 중지" "받아쓰기 종료" "듣기 중지" "중지" "멈춰"
                     "音声入力を停止" "音声入力停止" "停止" "ストップ"])

;; The language to listen for: whisper does better told it. (Not in the
;; prompts: whisper copies them out of noise.)
(local language-names
       {:auto ["auto" "automatic" "auto detect" "detect" "자동" "차동" "오토" "自動" "オート"]
        :en ["english" "영어" "잉글리시" "英語" "えいご" "イングリッシュ" "eigo"]
        :ko ["korean" "한국어" "한국말" "한글" "韓国語" "かんこくご" "hangugeo"
             "hangukeo" "hangul" "hangug-eo"
             ;; whisper's stutter
             "韓国国語"]
        :ja ["japanese" "일본어" "일본말" "日本語" "にほんご" "にっぽんご" "nihongo"
             "nippongo" "니혼고"]})

(local language-phrases {})
(each [lang names (pairs language-names)]
  (each [_ n (ipairs names)] (tset language-phrases n lang)))

;; What may come with a command without being part of what's picked
(local polite-endings ["해 주세요" "해주세요" "해 줘" "해줘" "하세요" "해요" "해"
                       "してください" "して下さい" "して" "する" "please"])
(local particles ["을" "를" "에" "의" "으로" "로" "を" "に" "の"])

(fn trim [s]
  (pick-values 1 (: (: s :gsub "^%s+" "") :gsub "%s+$" "")))

(fn normalize [text]
  "TEXT lowercased, full-width digits made ASCII, punctuation made spaces."
  (-> (or text "")
      (: :gsub "\239\188([\144-\153])" #(string.char (- (string.byte $1) 96)))
      (: :lower)
      (: :gsub "[%.,!%?;:\"()%[%]]" " ")
      (: :gsub "\226\128[\152\153\156\157]" " ") ; ‘’“”
      (: :gsub "\227\128[\129\130\140\141]" " ") ; 、。「」
      (: :gsub "\239\188[\129\140\159]" " ") ; ！，？
      (: :gsub "%s+" " ")
      (trim)))

(fn strip-end [s endings]
  (var out s)
  (each [_ e (ipairs endings)]
    (when (and (> (length out) (length e)) (= (out:sub (- (length e))) e))
      (set out (trim (out:sub 1 (- (length out) (length e)))))))
  out)

(fn strip-start [s starts]
  (var out s)
  (each [_ e (ipairs starts)]
    (when (= (out:sub 1 (+ (length e) 1)) (.. e " "))
      (set out (trim (out:sub (+ (length e) 2))))))
  out)

;; English number words; to/too/for/won/ate only when they're all there is
(local en-units {:zero 0 :one 1 :two 2 :three 3 :four 4 :five 5 :six 6 :seven 7
                 :eight 8 :nine 9 :ten 10 :eleven 11 :twelve 12 :thirteen 13
                 :fourteen 14 :fifteen 15 :sixteen 16 :seventeen 17 :eighteen 18
                 :nineteen 19})
(local en-tens {:twenty 20 :thirty 30 :forty 40 :fifty 50 :sixty 60 :seventy 70
                :eighty 80 :ninety 90})
(local en-sound-alikes {:to 2 :too 2 :for 4 :won 1 :ate 8})

(fn english-number [s]
  (let [words (icollect [w (: (s:gsub "-" " ") :gmatch "%S+")] w)]
    (if (and (= (length words) 1) (. en-sound-alikes (. words 1)))
        (. en-sound-alikes (. words 1))
        (do (var total 0)
            (var ok (> (length words) 0))
            (each [_ w (ipairs words) &until (not ok)]
              (if (. en-units w) (set total (+ total (. en-units w)))
                  (. en-tens w) (set total (+ total (. en-tens w)))
                  (= w :hundred) (set total (* (math.max total 1) 100))
                  (= w :and) nil
                  (set ok false)))
            (when ok total)))))

;; Sino-Korean and Japanese numerals: digits, and multipliers as strings
(local cjk-numerals
       [["일" 1] ["이" 2] ["삼" 3] ["사" 4] ["오" 5] ["육" 6] ["륙" 6] ["칠" 7] ["팔" 8]
        ["구" 9] ["십" :10] ["백" :100] ["영" 0] ["공" 0]
        ["一" 1] ["二" 2] ["三" 3] ["四" 4] ["五" 5] ["六" 6] ["七" 7] ["八" 8]
        ["九" 9] ["十" :10] ["百" :100] ["〇" 0] ["零" 0]
        ["きゅう" 9] ["じゅう" :10] ["ひゃく" :100] ["びゃく" :100] ["ぴゃく" :100]
        ["いち" 1] ["さん" 3] ["よん" 4] ["ろく" 6] ["なな" 7] ["しち" 7] ["はち" 8]
        ["ぜろ" 0] ["れい" 0] ["に" 2] ["し" 4] ["ご" 5] ["く" 9]])

(fn numeral-tokens [s vocabulary]
  "S as a sequence of VOCABULARY's values, longest match first, or nil."
  (let [out []]
    (var i 1)
    (var ok true)
    (while (and ok (<= i (length s)))
      (var hit nil)
      (each [_ [word value] (ipairs vocabulary) &until hit]
        (when (= (s:sub i (+ i (length word) -1)) word)
          (set hit [word value])))
      (if hit
          (do (table.insert out (. hit 2))
              (set i (+ i (length (. hit 1)))))
          (set ok false)))
    (when (and ok (> (length out) 0)) out)))

(fn numeral-value [tokens]
  "TOKENS of digits (numbers) and multipliers (strings) as a number: 二十三 23.
nil unless well formed."
  (var total 0)
  (var digit nil)
  (var ok true)
  (each [_ v (ipairs tokens) &until (not ok)]
    (if (= (type v) :number)
        (if digit (set ok false) (set digit v))
        (do (set total (+ total (* (or digit 1) (tonumber v))))
            (set digit nil))))
  (when ok (+ total (or digit 0))))

(local native-tens [["열" 10] ["스물" 20] ["스무" 20] ["서른" 30] ["마흔" 40] ["쉰" 50]])
(local native-units [["하나" 1] ["한" 1] ["둘" 2] ["두" 2] ["셋" 3] ["세" 3]
                     ["넷" 4] ["네" 4] ["다섯" 5] ["여섯" 6] ["일곱" 7] ["여덟" 8]
                     ["아홉" 9]])

(fn native-korean [s]
  "열두 12, 스물셋 23, 다섯 5."
  (var rest s)
  (var total 0)
  (each [_ [w v] (ipairs native-tens) &until (> total 0)]
    (when (= (rest:sub 1 (length w)) w)
      (set total v)
      (set rest (rest:sub (+ (length w) 1)))))
  (if (= rest "") (and (> total 0) total)
      (accumulate [found nil _ [w v] (ipairs native-units) &until found]
        (when (= rest w) (+ total v)))))

(fn number-in [s]
  "The number S says, or nil: digits, English words, Sino-Korean, native Korean
or Japanese numerals."
  (let [s (strip-end (trim s) ["번째" "번호" "번" "番目" "番" "号"])
        s (strip-start s ["number" "the" "item" "label" "hint"])
        compact (pick-values 1 (s:gsub "%s" ""))
        groups (icollect [g (s:gmatch "%d+")] g)]
    (if (= compact "") nil
        ;; \"3. Click 3.\" is a 3 said twice, not 33; two numbers, neither.
        (and (> (length groups) 1) (compact:match "^%d+$"))
        (let [first (. groups 1)]
          (when (accumulate [same true _ g (ipairs groups)] (and same (= g first)))
            (tonumber first)))
        (compact:match "^%d+$") (tonumber compact)
        (s:match "^[%a%s%-]+$") (english-number s)
        (let [tokens (numeral-tokens compact cjk-numerals)]
          (if tokens (numeral-value tokens) (native-korean compact))))))

(fn find-action [t]
  "The first action phrase in T: [action from to], or nil."
  (accumulate [found nil _ [action phrases] (ipairs action-phrases) &until found]
    (accumulate [f nil _ p (ipairs phrases) &until f]
      (let [at (t:find p 1 true)]
        (when at [action at (+ at (length p))])))))

(local switch-ends ["주세요" "줘" "해" "하기" "ください" "下さい" "て" "る"])
(local ko-switch ["전환" "바꿔" "바꾸기" "변경"])
(local ja-switch ["切り替え" "切りかえ" "切替" "変更" "変え"])

(fn ends-with [s e]
  (and (> (length s) (length e)) (= (s:sub (- (length e))) e)))

(fn language-in [t]
  "The language T, a normalized text, switches to: \"switch to Japanese\",
\"한국어로 전환\", \"英語に切り替えて\", \"韓国語を変更\", \"자동으로 바꿔 줘\"."
  (let [en (or (t:match "^switch to (.+)$") (t:match "^change to (.+)$")
               (t:match "^switch language to (.+)$"))
        rest (strip-end t switch-ends)
        ko (accumulate [found nil _ v (ipairs ko-switch) &until found]
             (when (ends-with rest v)
               (let [r (trim (rest:sub 1 (- (length rest) (length v))))]
                 (or (r:match "^(.-)%s*으로$") (r:match "^(.-)%s*로$")))))
        ja (accumulate [found nil _ v (ipairs ja-switch) &until found]
             (when (ends-with rest v)
               (let [r (trim (rest:sub 1 (- (length rest) (length v))))]
                 ;; whisper drops the particle: \"韓国語変更\"
                 (or (r:match "^(.-)%s*に$") (r:match "^(.-)%s*を$") r))))
        name (or en ko ja)]
    (when name
      (. language-phrases (trim (strip-end name ["language" "mode" "모드" "モード"]))))))

(fn once [text]
  "TEXT said once: whisper can loop, \"Korean, Korean, Korean...\"."
  (let [parts (icollect [p (text:gmatch "[^,%.。、]+")]
                (let [p (trim p)] (when (not= p "") p)))
        first (. parts 1)]
    (if (and (> (length parts) 1)
             (accumulate [same true _ p (ipairs parts)]
               (and same (= (p:lower) (first:lower)))))
        first
        text)))

(fn parse [text]
  "What TEXT, a spoken hint pick, asks for: {:action :number}, {:action :name}
or {:cancel true}; nil if nothing. The action is :click, :right, :double, :hold
or :hover, or nil if none was said."
  (let [t (normalize (once (or text "")))]
    (if (= t "") nil
        (. cancel-phrases t) {:cancel true}
        (language-in t) {:language (language-in t)}
        (accumulate [stop? false _ p (ipairs stop-phrases) &until stop?]
          (= (t:sub (- (length p))) p))
        {:stop true}
        (let [found (find-action t)
              rest (if found
                       (let [[_ from to] found]
                         (trim (.. (t:sub 1 (- from 1)) " " (t:sub to))))
                       t)
              rest (strip-start (strip-end rest polite-endings) ["on" "the"])
              name (strip-end rest particles)
              number (or (number-in rest) (number-in name))
              action (and found (. found 1))]
          (if number {: action : number}
              (> (length name) 1) {: action : name}
              ;; \"click\" alone
              action {: action})))))

(fn compact [s]
  "S without case, spaces or punctuation, its katakana made hiragana: whisper
writes りんご as リンゴ as it likes."
  (-> (: (or s "") :lower)
      (: :gsub "[%s%p]" "")
      (: :gsub "\227\131([\128-\182])"
         #(let [b (string.byte $1)]
            (if (>= b 160) (string.char 227 130 (- b 32))
                (string.char 227 129 (+ b 32)))))
      (: :gsub "\227\130([\161-\191])"
         #(string.char 227 129 (- (string.byte $1) 32)))
      (->> (pick-values 1))))

(fn chars [s]
  (icollect [_ c (utf8.codes s)] c))

(fn distance [a b]
  "The edit distance between the code point lists A and B."
  (var row (fcollect [j 0 (length b)] j))
  (for [i 1 (length a)]
    (let [next [i]]
      (for [j 1 (length b)]
        (tset next (+ j 1)
              (math.min (+ (. row (+ j 1)) 1) (+ (. next j) 1)
                        (+ (. row j) (if (= (. a i) (. b j)) 0 1)))))
      (set row next)))
  (. row (+ (length b) 1)))

(fn match-name [name texts]
  "The indices of TEXTS (an element's text each) that best match the spoken
NAME, ignoring case, spaces and punctuation (\"down loads\" is Downloads): a
whole match beats a start, which beats a part."
  (let [n (compact name)
        scored (icollect [i text (ipairs texts)]
                 (let [c (compact text)]
                   (when (> (length n) 0)
                     (if (= c n) [i 3]
                         (= (c:sub 1 (length n)) n) [i 2]
                         (c:find n 1 true) [i 1]))))
        best (accumulate [best 0 _ [_ s] (ipairs scored)] (math.max best s))]
    (if (> best 0)
        (icollect [_ [i s] (ipairs scored)] (when (= s best) i))
        ;; Misheard a little, 다운노드 for 다운로드: one slip in four, or
        ;; in three letters, パナナ for バナナ.
        (let [nc (chars n)
              allowed (if (= (length nc) 3) 1 (math.floor (/ (length nc) 4)))
              near (icollect [i text (ipairs texts)]
                     (let [c (compact text)]
                       (when (> (length c) 0)
                         [i (distance nc (chars c))])))
              least (accumulate [least math.huge _ [_ d] (ipairs near)]
                      (math.min least d))]
          (if (and (> allowed 0) (<= least allowed))
              (icollect [_ [i d] (ipairs near)] (when (= d least) i))
              [])))))

(local prompts
       {:en "Click 12. Right click 23. Double click 4. Cancel."
        :ko "12번 클릭. 오른쪽 클릭 23번. 더블 클릭 4번. 취소."
        :ja "12番をクリック。右クリック23番。ダブルクリック4番。キャンセル。"
        ;; For any of them: the language is left to whisper.
        :auto "Click 12. 3번 클릭. 3番をクリック. Cancel. 취소. Stop dictation."})

(local hints
       {:en "say a number: “12”, “right click 12”, “click Downloads”"
        :ko "번호를 말하세요: “12번”, “오른쪽 클릭 12번”, “다운로드 클릭”"
        :ja "番号を言ってください:「12番」「右クリック12番」「ダウンロードをクリック」"})

(fn prompt [lang] (or (. prompts lang) prompts.en))
(fn hint [lang] (or (. hints lang) hints.en))

(local language-labels {:auto "auto" :en "English" :ko "한국어" :ja "日本語"})
(fn language-label [lang] (or (. language-labels lang) lang))

{: parse : match-name : number-in : normalize : prompt : hint : language-label}
