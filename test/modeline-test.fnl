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
            (it "matches Emacs mode-line dimensions and insets"
                (fn []
                  (is.table-eq? (modeline.frame-above {:x 0
                                                       :y 500
                                                       :w 1512
                                                       :h 40})
                                {:x 15 :y 465 :w 1482 :h 35}
                                "Emacs frame dimensions")
                  (is.table-eq? (modeline.frame-above {:x 1512
                                                       :y 1300
                                                       :w 2560
                                                       :h 40})
                                {:x 1527 :y 1265 :w 2530 :h 35}
                                "same point geometry on a 5K display")))))
