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
