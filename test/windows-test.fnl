(local is (require :lib.testing.assert))
(local windows (require :windows))
(local files (require :files))
(local str (require :lib.string))

(describe "Windows and frames"
          (fn []
            (it "deletes other windows, then restores them on the same window"
                (fn []
                  (is.eq? (windows.sole-action nil 7) :delete "nothing deleted")
                  (is.eq? (windows.sole-action {:id 7} 7) :restore
                          "same window")
                  (is.eq? (windows.sole-action {:id 7} 8) :delete
                          "another window")))
            (it "scales Picture in Picture as a whole"
                (fn []
                  (let [before {:x 100 :y 100 :w 800 :h 450}
                        size #(let [{: w : h} (windows.scaled-size before $1)]
                                (.. (math.floor (+ w 0.5)) :x
                                    (math.floor (+ h 0.5))))]
                    (is.eq? (size {:w 780 :h 450}) :780x439
                            "a narrower target fits")
                    (is.eq? (size {:w 820 :h 450}) :820x461
                            "a wider target is covered")
                    (is.eq? (size {:w 400 :h 900}) :1600x900
                            "the larger scale wins when growing"))))
            (it "places Picture in Picture by the edges the command kept"
                (fn []
                  (let [before {:x 100 :y 100 :w 800 :h 450}
                        bounds {:x 0 :y 0 :w 1500 :h 1000}
                        at #(let [{: x : y} (windows.placed before $1 $2 bounds)]
                              (.. (math.floor x) "," (math.floor y)))]
                    (is.eq? (at {:x 90 :y 100 :w 810 :h 450} {:w 810 :h 455})
                            "90,100" "left border: keeps the right edge, top")
                    (is.eq? (at {:x 0 :y 0 :w 750 :h 1000} {:w 800 :h 450})
                            "0,275" "left half: centered on the free axis")
                    (is.eq? (at {:x -50 :y 0 :w 600 :h 1000} {:w 800 :h 450})
                            "0,275" "kept on the screen"))))
            (it "finds the next frame, wrapping around"
                (fn []
                  (let [same? #(= $1 $2)]
                    (is.eq? (windows.next-after [:a :b :c] :a same?) :b :next)
                    (is.eq? (windows.next-after [:a :b :c] :c same?) :a :wraps)
                    (is.eq? (windows.next-after [:a] :a same?) nil
                            "only one frame"))))))

(fn plan-of [answer]
  (let [{:save to-save : pending} (files.save-plan answer [:a :b :c])]
    (.. (str.join "" to-save) "|" (str.join "" pending))))

(describe :save-some-buffers
          (fn []
            (it "reads answers as save-some-buffers does"
                (fn []
                  (is.eq? (plan-of :y) :a|bc "y saves it")
                  (is.eq? (plan-of :n) :|bc "n skips it")
                  (is.eq? (plan-of "!") :abc| "! saves the rest")
                  (is.eq? (plan-of ".") :a| ". saves it and stops")
                  (is.eq? (plan-of :q) "|" "q stops")))))
