(local is (require :lib.testing.assert))
(local ic (require :lib.input-compose))

(describe "Input composition"
          (fn []
            (it "picks a scheme by input source"
                (fn []
                  (is.eq? (ic.scheme :com.apple.inputmethod.Korean.2SetKorean)
                          :hangul "2-Set Korean")
                  (is.eq? (ic.scheme :net.mtgto.inputmethod.macSKK.hiragana)
                          :hiragana :macSKK)
                  (is.eq? (ic.scheme :net.mtgto.inputmethod.macSKK.katakana)
                          :katakana "macSKK katakana")
                  (is.eq? (ic.scheme :com.apple.keylayout.US) nil :U.S.)))
            (it "composes 2-Set Hangul"
                (fn []
                  (is.eq? (ic.compose :hangul :gksrmf) "한글" "한글")
                  (is.eq? (ic.compose :hangul :dkssudgktpdy) "안녕하세요"
                          "final moves on")
                  (is.eq? (ic.compose :hangul :ekfrdl) "닭이"
                          "compound final")
                  (is.eq? (ic.compose :hangul :dhkd) "왕" "compound vowel")
                  (is.eq? (ic.compose :hangul :Rk) "까" "shifted consonant")
                  (is.eq? (ic.compose :hangul :rt) "ㄱㅅ" "bare consonants")
                  (is.eq? (ic.compose :hangul :g) "ㅎ" :half-typed)
                  (is.eq? (ic.compose :hangul :gk) "하" "half-typed syllable")))
            (it "composes kana from romaji"
                (fn []
                  (is.eq? (ic.compose :hiragana :nihongo) "にほんご"
                          :nihongo)
                  (is.eq? (ic.compose :hiragana :kitte) "きって" "small tsu")
                  (is.eq? (ic.compose :hiragana :shinbun) "しんぶn"
                          "trailing n is still being typed")
                  (is.eq? (ic.compose :hiragana :shinbun true) "しんぶん"
                          "a final n is ん")
                  (is.eq? (ic.compose :hiragana :kyouto) "きょうと" :youon)
                  (is.eq? (ic.compose :hiragana :ky) :ky "unfinished romaji")
                  (is.eq? (ic.compose :hiragana :ra-men true) "らーめん"
                          "long vowel")
                  (is.eq? (ic.compose :katakana :tokyo) "トキョ" :katakana)))
            (it "tells which keys compose"
                (fn []
                  (is.ok? (ic.composes? :hangul :k) :letter)
                  (is.ok? (not (ic.composes? :hangul " ")) :space)
                  (is.ok? (not (ic.composes? :hangul :1)) :digit)
                  (is.ok? (ic.composes? :hiragana "-") "long vowel mark")
                  (is.ok? (not (ic.composes? nil :k)) "no scheme")))))
