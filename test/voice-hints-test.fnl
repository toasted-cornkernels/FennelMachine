(local is (require :lib.testing.assert))
(local vh (require :lib.voice-hints))

(fn show [r]
  (if (not r) :nil
      r.cancel :cancel
      r.stop :stop
      r.language (.. "lang " r.language)
      (.. (or r.action "-") " " (tostring (or r.number r.name "")))))

(describe "Voice hints" (fn []
                          (it "reads numbers"
                              (fn []
                                (each [_ [text want] (ipairs [[:12. "- 12"]
                                                              ["Number 8."
                                                               "- 8"]
                                                              [:2. "- 2"]
                                                              ["twenty three"
                                                               "- 23"]
                                                              [:Twenty-three
                                                               "- 23"]
                                                              ["one hundred and five"
                                                               "- 105"]
                                                              [:for "- 4"]
                                                              ["１２" "- 12"]
                                                              ["12번." "- 12"]
                                                              ["십이" "- 12"]
                                                              ["열두 번"
                                                               "- 12"]
                                                              ["스물셋"
                                                               "- 23"]
                                                              ["백삼"
                                                               "- 103"]
                                                              ["12番。"
                                                               "- 12"]
                                                              ["二十三"
                                                               "- 23"]
                                                              ["じゅうに"
                                                               "- 12"]
                                                              ["四番目"
                                                               "- 4"]])]
                                  (is.eq? (show (vh.parse text)) want text))))
                          (it "reads actions"
                              (fn []
                                (each [_ [text want] (ipairs [["Click 7."
                                                               "click 7"]
                                                              ["Right click 23."
                                                               "right 23"]
                                                              ["Double click for"
                                                               "double 4"]
                                                              ["Hover over 105."
                                                               "hover 105"]
                                                              ["Press and hold 3"
                                                               "hold 3"]
                                                              ["3번 클릭."
                                                               "click 3"]
                                                              ["오른쪽 클릭 23."
                                                               "right 23"]
                                                              ["더블 클릭 4번"
                                                               "double 4"]
                                                              ["우클릭 5번 해줘"
                                                               "right 5"]
                                                              ["3番をクリック。"
                                                               "click 3"]
                                                              ["右クリック 23."
                                                               "right 23"]
                                                              ["ダブルクリック4番。"
                                                               "double 4"]
                                                              ["5番を長押し"
                                                               "hold 5"]
                                                              [:Click.
                                                               "click "]])]
                                  (is.eq? (show (vh.parse text)) want text))))
                          (it "reads names"
                              (fn []
                                (each [_ [text want] (ipairs [["Click Downloads."
                                                               "click downloads"]
                                                              ["Click on the Downloads folder"
                                                               "click downloads folder"]
                                                              ["다운로드 클릭."
                                                               "click 다운로드"]
                                                              ["다운로드를 클릭해 주세요"
                                                               "click 다운로드"]
                                                              ["ダウンロードをクリック。"
                                                               "click ダウンロード"]
                                                              [:Downloads
                                                               "- downloads"]])]
                                  (is.eq? (show (vh.parse text)) want text))))
                          (it "cancels, and ignores nothing"
                              (fn []
                                (is.eq? (show (vh.parse :Cancel.)) :cancel :en)
                                (is.eq? (show (vh.parse "취소.")) :cancel :ko)
                                (is.eq? (show (vh.parse "キャンセル。"))
                                        :cancel :ja)
                                (is.eq? (show (vh.parse "")) :nil :empty)
                                (is.eq? (show (vh.parse " . ")) :nil
                                        :punctuation)
                                (is.eq? (vh.number-in "이사") nil
                                        "a word, not 2 4")
                                (is.eq? (vh.number-in :downloads) nil
                                        "not a number")
                                (is.eq? (vh.number-in "3 3") 3 "said twice")
                                (is.eq? (vh.number-in "3 4") nil "two numbers")
                                (is.eq? (show (vh.parse "Stop dictation."))
                                        :stop "stop dictation")
                                (is.eq? (show (vh.parse "바다 쓰기 중지"))
                                        :stop "중지, misheard")
                                (is.eq? (show (vh.parse "音声入力を停止。"))
                                        :stop "停止")
                                (is.eq? (show (vh.parse :Cheesaw.)) :cancel
                                        "취소 heard as English")
                                (is.eq? (show (vh.parse "Switch to Korean."))
                                        "lang ko" "switch to")
                                (is.eq? (show (vh.parse "Switch to Korean, switch to Korean, switch to Korean"))
                                        "lang ko" :looped)
                                (is.eq? (show (vh.parse "switch to japanese mode"))
                                        "lang ja" :mode)
                                (is.eq? (show (vh.parse "Change to English."))
                                        "lang en" "change to")
                                (is.eq? (show (vh.parse "Switch to auto."))
                                        "lang auto" :auto)
                                (is.eq? (show (vh.parse "한국어로 전환"))
                                        "lang ko" "로 전환")
                                (is.eq? (show (vh.parse "일본어로 바꿔 줘"))
                                        "lang ja" "바꿔 줘")
                                (is.eq? (show (vh.parse "자동으로 전환해 주세요"))
                                        "lang auto" "으로, polite")
                                (is.eq? (show (vh.parse "英語に切り替えて"))
                                        "lang en" "に切り替えて")
                                (is.eq? (show (vh.parse "日本語に切り替えてください。"))
                                        "lang ja" :polite)
                                (is.eq? (show (vh.parse "自動に変更"))
                                        "lang auto" "変更")
                                (is.eq? (show (vh.parse "韓国語を変更。"))
                                        "lang ko" "を変更")
                                (is.eq? (show (vh.parse "韓国語変更。"))
                                        "lang ko" "no particle")
                                (is.eq? (show (vh.parse "設定変更"))
                                        "- 設定変更"
                                        "not a language: a name")
                                (is.eq? (show (vh.parse "韓国国語に変えてください。"))
                                        "lang ko" "stuttered 韓国国語")
                                (is.eq? (show (vh.parse :Korean.)) "- korean"
                                        "a name alone is a name")
                                (is.eq? (show (vh.parse "한국어"))
                                        "- 한국어" "here too")
                                (is.eq? (show (vh.parse "日本語"))
                                        "- 日本語" "and here")
                                (is.eq? (show (vh.parse "Switch to Downloads"))
                                        "- switch to downloads" "not a language")
                                (is.eq? (show (vh.parse "Click Korean"))
                                        "click korean" "a name still")
                                (is.eq? (table.concat (vh.match-name "リンゴ"
                                                                     ["バナナ"
                                                                      "りんご"])
                                                      ",")
                                        :2 "kana folded")
                                (is.eq? (table.concat (vh.match-name "ダウンロード"
                                                                     ["だうんろーど"])
                                                      ",")
                                        :1 "katakana with ー")
                                (is.eq? (table.concat (vh.match-name "다운노드"
                                                                     ["다운로드"
                                                                      "설정"])
                                                      ",")
                                        :1 "one slip")
                                (is.eq? (table.concat (vh.match-name :Downlods
                                                                     [:Documents
                                                                      :Downloads])
                                                      ",")
                                        :2 :typo-ish)
                                (is.eq? (table.concat (vh.match-name "설명"
                                                                     ["설정"])
                                                      ",")
                                        "" "too short for a slip")
                                (is.eq? (table.concat (vh.match-name "パナナ"
                                                                     ["バナナ"
                                                                      "りんご"])
                                                      ",")
                                        :1 "three, one slip")
                                (is.eq? (table.concat (vh.match-name :Banana
                                                                     [:Bandana
                                                                      :Banane])
                                                      ",")
                                        "1,2" :ties)))
                          (it "matches names to what's on screen"
                              (fn []
                                (let [texts [:Downloads
                                             "Download history"
                                             :Documents
                                             "Go to downloads"
                                             :Desktop]]
                                  (is.eq? (table.concat (vh.match-name :downloads
                                                                       texts)
                                                        ",")
                                          :1 "whole beats start")
                                  (is.eq? (table.concat (vh.match-name "down loads"
                                                                       texts)
                                                        ",")
                                          :1 :spaces)
                                  (is.eq? (table.concat (vh.match-name :download
                                                                       texts)
                                                        ",")
                                          "1,2" :starts)
                                  (is.eq? (table.concat (vh.match-name :desk
                                                                       texts)
                                                        ",")
                                          :5 "a start")
                                  (is.eq? (table.concat (vh.match-name :music
                                                                       texts)
                                                        ",")
                                          "" :none))))))
