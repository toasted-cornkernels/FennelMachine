(local is (require :lib.testing.assert))
(local modeline (require :lib.modeline))

(describe :Modeline
          (fn []
            (it "shows app, window, mode and time"
                (fn []
                  (let [system {:wifi "WiFi:Home"
                                :bluetooth "BT:off"
                                :battery "Bat:85%"}
                        line (modeline.line-data :Safari :Example :Web "12:34"
                                                 system)]
                    (is.eq? line.app :Safari "app segment")
                    (is.eq? line.title :Example "window segment")
                    (is.eq? line.mode :Web "mode segment")
                    (is.eq? line.time "12:34" "clock segment")
                    (is.eq? line.system.wifi "WiFi:Home" "Wi-Fi status")
                    (is.eq? line.system.bluetooth "BT:off" "Bluetooth status")
                    (is.eq? line.system.battery "Bat:85%" "battery status"))))
            (it "falls back to Desktop and Global"
                (fn []
                  (let [line (modeline.line-data nil nil nil "12:34" {})]
                    (is.eq? line.app :Desktop "desktop label")
                    (is.eq? line.mode :Global "global mode")
                    (is.eq? line.time "12:34" :clock))))
            (it "lists minor modes after the major mode"
                (fn []
                  (is.eq? (. (modeline.line-data :Safari nil :Safari "12:34" {}
                                                 [:Reader])
                             :mode) "Safari Reader"
                          "major then minor")))
            (it "flags documents like Emacs' modified flag"
                (fn []
                  (is.eq? (modeline.buffer-flag :Edited) "**" :modified)
                  (is.eq? (modeline.buffer-flag "") "--" :saved)
                  (is.eq? (modeline.buffer-flag :Locked) "%%" :locked)
                  (is.eq? (modeline.buffer-flag nil) nil "not a document")
                  (is.eq? (. (modeline.line-data :TextEdit :notes.txt :TextEdit
                                                 "12:34" {} [] "**")
                             :title) "** notes.txt"
                          "flag before the title")
                  (is.eq? (. (modeline.line-data :Safari :Example :Safari
                                                 "12:34" {} [] nil)
                             :title) :Example
                          "no flag")))
            (it "spans the screen at Emacs mode-line height"
                (fn []
                  (is.table-eq? (modeline.frame-above {:x 0
                                                       :y 500
                                                       :w 1512
                                                       :h 40})
                                {:x 0 :y 465 :w 1512 :h 35}
                                "Emacs frame dimensions")
                  (is.table-eq? (modeline.frame-above {:x 1512
                                                       :y 1300
                                                       :w 2560
                                                       :h 40})
                                {:x 1512 :y 1265 :w 2560 :h 35}
                                "same point geometry on a 5K display")))))
