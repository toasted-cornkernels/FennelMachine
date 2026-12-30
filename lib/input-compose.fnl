"
Input-method composition for text typed into an event tap, such as the
minibuffer's: the keys arrive as Latin letters before any input method sees
them, so the minibuffer composes them itself, as the input method would.

`scheme` tells the scheme for an input source ID: :hangul for 2-Set Korean,
:hiragana or :katakana for Japanese romaji input; `compose` turns a run of
typed keys into the text that scheme makes of it.
"

(local {: reduce
        : assoc
        : str
        : map
        : find-first
        : zipmap
        : range
        : keys
        : merge} (require :lib.core))

(fn chars-of [s]
  (map utf8.char [(utf8.codepoint s 1 -1)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Hangul, 2-Set (dubeolsik)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local jamo-of-key {:r "ㄱ"
                    :R "ㄲ"
                    :s "ㄴ"
                    :e "ㄷ"
                    :E "ㄸ"
                    :f "ㄹ"
                    :a "ㅁ"
                    :q "ㅂ"
                    :Q "ㅃ"
                    :t "ㅅ"
                    :T "ㅆ"
                    :d "ㅇ"
                    :w "ㅈ"
                    :W "ㅉ"
                    :c "ㅊ"
                    :z "ㅋ"
                    :x "ㅌ"
                    :v "ㅍ"
                    :g "ㅎ"
                    :k "ㅏ"
                    :o "ㅐ"
                    :O "ㅒ"
                    :i "ㅑ"
                    :j "ㅓ"
                    :p "ㅔ"
                    :P "ㅖ"
                    :u "ㅕ"
                    :h "ㅗ"
                    :y "ㅛ"
                    :n "ㅜ"
                    :b "ㅠ"
                    :m "ㅡ"
                    :l "ㅣ"})

(fn index-map [s]
  "Each character of S mapped to its 0-based index."
  (let [cs (chars-of s)]
    (zipmap cs (range (length cs)))))

(local initials
       (index-map "ㄱㄲㄴㄷㄸㄹㅁㅂㅃㅅㅆㅇㅈㅉㅊㅋㅌㅍㅎ"))

(local medials
       (index-map "ㅏㅐㅑㅒㅓㅔㅕㅖㅗㅘㅙㅚㅛㅜㅝㅞㅟㅠㅡㅢㅣ"))

;; Index 0 is no final consonant.
(local finals
       (index-map " ㄱㄲㄳㄴㄵㄶㄷㄹㄺㄻㄼㄽㄾㄿㅀㅁㅂㅄㅅㅆㅇㅈㅊㅋㅌㅍㅎ"))

(local compound-medials {"ㅗㅏ" "ㅘ"
                         "ㅗㅐ" "ㅙ"
                         "ㅗㅣ" "ㅚ"
                         "ㅜㅓ" "ㅝ"
                         "ㅜㅔ" "ㅞ"
                         "ㅜㅣ" "ㅟ"
                         "ㅡㅣ" "ㅢ"})

(local compound-finals {"ㄱㅅ" "ㄳ"
                        "ㄴㅈ" "ㄵ"
                        "ㄴㅎ" "ㄶ"
                        "ㄹㄱ" "ㄺ"
                        "ㄹㅁ" "ㄻ"
                        "ㄹㅂ" "ㄼ"
                        "ㄹㅅ" "ㄽ"
                        "ㄹㅌ" "ㄾ"
                        "ㄹㅍ" "ㄿ"
                        "ㄹㅎ" "ㅀ"
                        "ㅂㅅ" "ㅄ"})

;; A compound final split back into its two consonants.
(local split-finals (reduce (fn [m [pair final]]
                              (assoc m final (chars-of pair)))
                            {} compound-finals))

(fn syllable [{: l : v : t}]
  "The text of a syllable being built from initial L, medial V and final T,
  any of them missing."
  (if (and l v)
      (utf8.char (+ 44032 (* (. initials l) 588) (* (. medials v) 28)
                    (if t (. finals t) 0)))
      (str l v t)))

(fn commit [state]
  (assoc state :out (.. state.out (syllable state)) :l nil :v nil :t nil))

(fn add-consonant [{: l : v : t &as state} j]
  (if (and l v (not t) (. finals j)) (assoc state :t j)
      (and l v t (. compound-finals (.. t j))) (assoc state :t
                                                      (. compound-finals
                                                         (.. t j)))
      (and (not l) (not v)) (assoc state :l j)
      (assoc (commit state) :l j)))

(fn add-vowel [{: l : v : t &as state} j]
  (if (and v (not t) (. compound-medials (.. v j)))
      (assoc state :v (. compound-medials (.. v j)))
      (and l (not v))
      (assoc state :v j)
      ;; A final consonant moves on to start the next syllable: 각+ㅏ is 가가.
      t
      (let [[kept moved] (or (. split-finals t) [nil t])]
        (assoc (commit (assoc state :t kept)) :l moved :v j))
      (and (not l) (not v))
      (assoc state :v j)
      (assoc (commit state) :v j)))

(fn compose-hangul [keys]
  "The Hangul that KEYS typed on a 2-Set Korean keyboard make."
  (let [state (reduce (fn [state k]
                        (let [j (or (. jamo-of-key k) (. jamo-of-key (k:lower)))]
                          (if (not j)
                              (let [done (commit state)]
                                (assoc done :out (.. done.out k)))
                              (. initials j)
                              (add-consonant state j)
                              (add-vowel state j))))
                      {:out ""} (chars-of keys))]
    (. (commit state) :out)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Kana, from romaji
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn row [consonant kana]
  "Romaji for the a-i-u-e-o row of CONSONANT spelt as the five KANA."
  (zipmap (map #(.. consonant $1) [:a :i :u :e :o]) (chars-of kana)))

(fn youon-row [consonant base]
  "Romaji for CONSONANT+ya/yu/yo (and yi/ye) as BASE with small ゃゅょ."
  {(.. consonant :ya) (.. base "ゃ")
   (.. consonant :yi) (.. base "ぃ")
   (.. consonant :yu) (.. base "ゅ")
   (.. consonant :ye) (.. base "ぇ")
   (.. consonant :yo) (.. base "ょ")})

(local romaji (merge (row "" "あいうえお") (row :k "かきくけこ")
                     (row :s "さしすせそ") (row :t "たちつてと")
                     (row :n "なにぬねの") (row :h "はひふへほ")
                     (row :m "まみむめも") (row :r "らりるれろ")
                     (row :g "がぎぐげご") (row :z "ざじずぜぞ")
                     (row :d "だぢづでど") (row :b "ばびぶべぼ")
                     (row :p "ぱぴぷぺぽ") (row :x "ぁぃぅぇぉ")
                     (youon-row :k "き") (youon-row :s "し")
                     (youon-row :t "ち") (youon-row :c "ち")
                     (youon-row :n "に") (youon-row :h "ひ")
                     (youon-row :m "み") (youon-row :r "り")
                     (youon-row :g "ぎ") (youon-row :z "じ")
                     (youon-row :j "じ") (youon-row :d "ぢ")
                     (youon-row :b "び") (youon-row :p "ぴ")
                     {:ya "や"
                      :yu "ゆ"
                      :yo "よ"
                      :ye "いぇ"
                      :wa "わ"
                      :wi "うぃ"
                      :wu "う"
                      :we "うぇ"
                      :wo "を"
                      :shi "し"
                      :sha "しゃ"
                      :shu "しゅ"
                      :she "しぇ"
                      :sho "しょ"
                      :chi "ち"
                      :cha "ちゃ"
                      :chu "ちゅ"
                      :che "ちぇ"
                      :cho "ちょ"
                      :tsu "つ"
                      :fu "ふ"
                      :fa "ふぁ"
                      :fi "ふぃ"
                      :fe "ふぇ"
                      :fo "ふぉ"
                      :ji "じ"
                      :ja "じゃ"
                      :ju "じゅ"
                      :je "じぇ"
                      :jo "じょ"
                      :va "ゔぁ"
                      :vi "ゔぃ"
                      :vu "ゔ"
                      :ve "ゔぇ"
                      :vo "ゔぉ"
                      :thi "てぃ"
                      :dhi "でぃ"
                      :xya "ゃ"
                      :xyu "ゅ"
                      :xyo "ょ"
                      :xtu "っ"
                      :xtsu "っ"
                      :xwa "ゎ"
                      :nn "ん"
                      "n'" "ん"
                      :xn "ん"
                      :- "ー"
                      "," "、"
                      :. "。"
                      "[" "「"
                      "]" "」"}))

(local longest-romaji (reduce #(math.max $1 (length $2)) 0 (keys romaji)))

;; Every proper prefix of a romaji spelling, i.e. input still being typed.
(local romaji-prefixes (reduce (fn [m spelling]
                                 (reduce #(assoc $1 (spelling:sub 1 $2) true) m
                                         (range 1 (length spelling))))
                               {} (keys romaji)))

(fn vowel? [c] (and (c:find "^[aiueo]$") true))

(fn compose-kana [keys final?]
  "The hiragana that romaji KEYS spell. The unfinished romaji at the end stays
  as it is, unless FINAL?, when a trailing n is ん."
  (let [keys (keys:lower)
        n (length keys)]
    (fn step [i out]
      (if (> i n) out (let [c (keys:sub i i)
                            next (keys:sub (+ i 1) (+ i 1))
                            rest (keys:sub i)
                            spelling (find-first #(. romaji
                                                     (keys:sub i (+ i $1 -1)))
                                                 (range longest-romaji 0 -1))]
                        (if spelling
                            (step (+ i spelling)
                                  (.. out
                                      (. romaji (keys:sub i (+ i spelling -1)))))
                            ;; A doubled consonant is a small っ: kka is っか.
                            (and (= c next) (c:find "^[bcdfghjkmpqrstvwxyz]$"))
                            (step (+ i 1) (.. out "っ"))
                            ;; n before a consonant is ん.
                            (and (= c :n) (not= next "") (not (vowel? next))
                                 (not= next :y))
                            (step (+ i 1) (.. out "ん"))
                            (. romaji-prefixes rest)
                            (.. out (if (and final? (= rest :n)) "ん" rest))
                            (step (+ i 1) (.. out c))))))

    (step 1 "")))

(fn katakana [s]
  "S with its hiragana as katakana."
  (pick-values 1 (s:gsub "\227[\129\130][\128-\191]"
                         #(let [cp (utf8.codepoint $1)]
                            (when (and (>= cp 12353) (<= cp 12438))
                              (utf8.char (+ cp 96)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Schemes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn scheme [source-id]
  "The composition scheme for the input source SOURCE-ID, or nil for one that
  types its keys as they are."
  (let [id (or source-id "")]
    (if (id:find :Korean.2Set 1 true)
        :hangul
        (or (id:find "[Kk]atakana") (id:find :Japanese.Katakana 1 true))
        :katakana
        (or (id:find :macSKK.hiragana 1 true) (id:find :Kotoeri 1 true)
            (id:find :Japanese 1 true))
        :hiragana
        nil)))

(fn composes? [scheme chars]
  "Whether SCHEME composes the typed CHARS rather than taking them as they are."
  (and scheme chars (= (length chars) 1)
       (if (= scheme :hangul) (chars:find "^%a$")
           (chars:find "^[%a%-,%.%[%]']$")) true))

(fn compose [scheme keys final?]
  "The text that SCHEME makes of the typed KEYS. With FINAL?, the composition
  ends there, so nothing is left half-typed."
  (if (= scheme :hangul) (compose-hangul keys)
      (= scheme :katakana) (katakana (compose-kana keys final?))
      (compose-kana keys final?)))

{: scheme : composes? : compose : compose-hangul : compose-kana : katakana}
