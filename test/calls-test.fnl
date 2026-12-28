(local is (require :lib.testing.assert))
(local calls (require :calls))
(local holders (require :lib.holders))
(local str (require :lib.string))

(describe :calls (fn []
                   (it "keeps when each app started recording"
                       (fn []
                         (let [since (calls.recording-since {:a 10 :b 20}
                                                            [:b :c] 30)]
                           (is.eq? (. since :a) nil :stopped)
                           (is.eq? (. since :b) 20 "still recording")
                           (is.eq? (. since :c) 30 "just started"))))
                   (it "counts a call app recording for a few seconds as a call"
                       (fn []
                         (let [recording {:com.apple.FaceTime 100
                                          :org.hammerspoon.Hammerspoon 0}]
                           (is.eq? (calls.in-call-among? recording
                                                         calls.call-apps 101)
                                   false "just started")
                           (is.eq? (calls.in-call-among? recording
                                                         calls.call-apps 104)
                                   true :settled)
                           (is.eq? (calls.in-call-among? {:org.hammerspoon.Hammerspoon 0}
                                                         calls.call-apps 100)
                                   false "not a call app"))))))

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
