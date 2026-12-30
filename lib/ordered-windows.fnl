;; `hs.window.orderedWindows` that doesn't stall on a hung app.
;;
;; It asks every running app for its windows, several times over, and an app
;; whose main thread is stuck makes each request wait out the accessibility
;; timeout (1.5 s here): one hung Emacs made it take 4.5 s.  Here only apps
;; with windows on screen are asked, after a probe with a short timeout, and
;; an app failing the probe is left out for a while, twice as long each time
;; it fails again, so a hung app costs a probe only now and then.

(local {: atom
        : deref
        : swap!
        : assoc
        : distinct
        : keep
        : filter
        : mapcat
        : reduce
        : assoc!} (require :lib.core))

(local probe-timeout 0.1)
(local first-retry 30)
(local max-retry 900)

;; pid -> {:until when to probe it again :wait the current backoff}.
(local unresponsive (atom {}))

(fn responsive? [app]
  "Whether APP answers accessibility requests promptly."
  (let [pid (app:pid)
        now (hs.timer.secondsSinceEpoch)
        skipped (. (deref unresponsive) pid)]
    (if (and skipped (< now skipped.until))
        false
        (let [element (hs.axuielement.applicationElement app)
              started (hs.timer.absoluteTime)]
          (when element
            (pcall #(element:setTimeout probe-timeout))
            (pcall #(element:attributeValue :AXWindows)))
          (let [slow? (or (not element)
                          (>= (- (hs.timer.absoluteTime) started)
                              (* 0.9 probe-timeout 1000000000)))]
            (swap! unresponsive assoc pid
                   (when slow?
                     (let [wait (if skipped
                                    (math.min max-retry (* 2 skipped.wait))
                                    first-retry)]
                       {:until (+ now wait) : wait})))
            (not slow?))))))

(fn windows-of [pid ?own?]
  "The windows of the app PID to list; see `ordered-windows` for ?OWN?."
  (let [app (hs.application.applicationForPID pid)]
    (if (= pid hs.processInfo.processID)
        (if (and ?own? app)
            (filter #(= ($1:subrole) :AXStandardWindow) (app:visibleWindows))
            [])
        (if (and app (> (app:kind) 0) (responsive? app))
            (app:visibleWindows)
            []))))

(fn ordered-windows [?own? ?infos]
  "Visible windows, front to back, of the apps that respond. With ?OWN?,
  Hammerspoon's own standard windows too, such as the console, but not its
  canvases; it has no Dock icon, so it is otherwise left out. ?INFOS is
  `(hs.window.list true)`, if the caller has it already."
  (let [pids (distinct (keep #$1.kCGWindowOwnerPID
                             (or ?infos (hs.window.list true) [])))
        by-id (reduce (fn [m win]
                        (assoc! m (or (win:id) -1) win))
                      {} (mapcat #(windows-of $1 ?own?) pids))]
    (keep #(. by-id $1) (hs.window._orderedwinids))))

{: ordered-windows : responsive?}
