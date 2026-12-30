"
Releasing hs.canvas objects.

`canvas:delete` hides a canvas, but its window stays in the window server,
backing store and all (megabytes for a full-screen overlay), until Lua
garbage-collects the canvas userdata. The userdata is tiny, so Lua sees no
pressure to collect it: one-shot overlays (hints, menus, HUDs) used to pile
up by the hundred. `release` deletes a canvas and schedules a full collection
once releases go quiet.
"

(local collect-delay 1)

;; Two passes: the first runs finalizers, such as a stopped timer's, which
;; release callbacks that may hold the canvas for the second to free.
(local collector (hs.timer.delayed.new collect-delay
                                       #(do
                                          (collectgarbage)
                                          (collectgarbage))))

(fn release [canvas ?fade]
  "Delete CANVAS, fading out over ?FADE seconds, and collect garbage a moment
  after the last release so its window is freed."
  (when canvas
    (if ?fade (: canvas :delete ?fade) (: canvas :delete))
    (: collector :start (+ collect-delay (or ?fade 0))))
  nil)

{: release}
