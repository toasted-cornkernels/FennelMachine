(local is (require :lib.testing.assert))
(local calls (require :calls))
(local holders (require :lib.holders))
(local str (require :lib.string))
(local {: merge : distinct} (require :lib.core))

(describe :calls
          (fn []
            (it "keeps when each app started recording"
                (fn []
                  (let [since (calls.recording-since {:a 10 :b 20} [:b :c] 30)]
                    (is.eq? (. since :a) nil :stopped)
                    (is.eq? (. since :b) 20 "still recording")
                    (is.eq? (. since :c) 30 "just started"))))
            (it "reads mic-users' output"
                (fn []
                  (let [[a b] (calls.parse-processes "12\t34\t1\t0\n56\t56\t0\t1\n")]
                    (is.eq? a.pid 12 "responsible pid")
                    (is.eq? a.input? true :records)
                    (is.eq? a.output? false "doesn't play")
                    (is.eq? b.output? true :plays)
                    (is.eq? (. (calls.parse-processes "12\t34\n") 1 :input?)
                            true "an old build's line records"))))
            (it "knows call sites"
                (fn []
                  (is.eq? (calls.on-call-site? "https://meet.google.com/abc-defg-hij")
                          true :Meet)
                  (is.eq? (calls.on-call-site? "https://us02web.zoom.us/wc/1")
                          true "a subdomain")
                  (is.eq? (calls.on-call-site? "https://docs.google.com/x")
                          false "not a call site")))
            (it "decides calls as the rules say"
                (fn []
                  (let [sites-asked []
                        theory (calls.theory-with #(do
                                                     (table.insert sites-asked
                                                                   $1)
                                                     (= $1 :com.apple.Safari)))
                        call? (fn [situation]
                                (calls.call? theory
                                             (merge {:recording {}
                                                     :playing []
                                                     :now 100}
                                                    situation)))
                        slack {:com.tinyspeck.slackmacgap 90}
                        safari {:com.apple.Safari 90}
                        firefox {:org.mozilla.firefox 90}]
                    (is.eq? (call? {:recording {:com.tinyspeck.slackmacgap 99}})
                            false "a call app just started")
                    (is.eq? (call? {:recording slack}) true
                            "a call app, settled")
                    (is.eq? (call? {:recording {:org.hammerspoon.Hammerspoon 0}})
                            false "not a call app")
                    (is.eq? (call? {:recording safari :camera-on? true}) true
                            "a browser with a camera")
                    (is.eq? (call? {:recording safari}) false
                            "browser dictation")
                    (is.eq? (call? {:recording safari
                                    :playing [:com.apple.Safari]})
                            true "a call without video on a call site")
                    (is.eq? (call? {:recording firefox
                                    :playing [:org.mozilla.firefox]})
                            false "dictating with sound, no call site")
                    (is.eq? (call? {:camera-on? true}) false "Photo Booth")
                    (is.eq? (call? {:camera-on? true :was-call? true}) true
                            "muted, video on")
                    (is.eq? (call? {:recording safari :was-call? true}) true
                            "goes on while recording")
                    (is.eq? (call? {:was-call? true}) false "ends with neither")
                    (is.eq? (str.join " " (distinct sites-asked))
                            "com.apple.Safari org.mozilla.firefox"
                            "call sites asked only for a browser playing and recording"))))))

(describe :holders
          (fn []
            (it "acquires once for the first holder"
                (fn []
                  (let [acquired []
                        resource (holders.new {:acquire #(table.insert acquired
                                                                       $1)
                                               :release #nil
                                               :linger 60})]
                    (resource.hold :a)
                    (resource.hold :b :value)
                    (is.eq? (str.join " " acquired) :a "acquired by the first")
                    (is.eq? (str.join " "
                                      (doto (resource.holders) (table.sort)))
                            "a b" "both hold")
                    (is.eq? (. (resource.held) :b) :value "values kept")
                    (resource.release :a)
                    (resource.release :b)
                    (is.eq? (length (resource.holders)) 0 "none left")
                    (resource.hold :c)
                    (is.eq? (str.join " " acquired) :a
                            "held again within the grace period"))))))
