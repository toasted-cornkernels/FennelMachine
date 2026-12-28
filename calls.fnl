"
Calls, going by which apps record from the microphone.

When an input device goes into or out of use, and every few seconds while one
is in use, bin/mic-users.swift lists the processes recording, each by the app
responsible for it, so that a browser's WebKit processes count as the browser.
A call app counts as on a call once it has recorded for `settle` seconds, which
leaves out a voice message or a moment of dictation. Hooks are rechecked
whenever that changes, so a global minor mode such as config.fnl's Call can
turn Do Not Disturb on for the call.
"

(require-macros :lib.clojure)
(local {: atom
        : deref
        : swap!
        : assoc
        : keep
        : keys
        : some
        : reduce
        : includes?
        : boolean} (require :lib.core))

(local str (require :lib.string))
(local swift (require :lib.swift))

(local log (hs.logger.new :calls.fnl :info))

(local settle 3)
(local poll-interval 5)

;; Video call apps, and browsers for calls on the web (Meet, Teams, Zoom).
(local call-apps [:com.apple.FaceTime
                  :us.zoom.xos
                  :com.microsoft.teams2
                  :com.microsoft.teams
                  :com.tinyspeck.slackmacgap
                  :com.hnc.Discord
                  :com.cisco.webexmeetingsapp
                  :Cisco-Systems.Spark
                  :com.kakao.KakaoTalkMac
                  :net.whatsapp.WhatsApp
                  :desktop.WhatsApp
                  :jp.naver.line.mac
                  :org.whispersystems.signal-desktop
                  :com.skype.skype
                  :com.amazon.Amazon-Chime
                  :com.apple.Safari
                  :org.mozilla.firefox
                  :com.google.Chrome
                  :company.thebrowser.Browser
                  :com.microsoft.edgemac
                  :com.brave.Browser])

;; :recording maps the bundle ids of the apps recording to when they started;
;; :devices holds the input devices watched, :poller polls while one is in
;; use and :settler rechecks once a new recording has lasted `settle` seconds.
(local state (atom {:recording {}
                    :devices nil
                    :poller nil
                    :settler nil
                    :watching? false}))

(local with-helper
       (swift.builder {:name :mic-users
                       :unavailable #(log.w "can't tell which apps record:" $1)}))

(fn recording-since [previous bundle-ids now]
  "The map of BUNDLE-IDS to when each started recording: when PREVIOUS has it,
  or NOW."
  (reduce #(assoc $1 $2 (or (. previous $2) now)) {} bundle-ids))

(fn responsible-pids [output]
  "The pids of the apps responsible for recording, from mic-users' OUTPUT."
  (keep #(tonumber (string.match $1 "^(%d+)")) (str.split output "\n")))

(fn in-call-among? [recording apps now]
  "Whether one of APPS has recorded for `settle` seconds by NOW, going by
  RECORDING, a map of bundle ids to start times."
  (boolean (some (fn [[bundle-id since]]
                   (and (includes? apps bundle-id) (>= (- now since) settle)))
                 recording)))

(fn recheck []
  ((. (require :lib.modes) :recheck-hooks)))

(fn update-recording [bundle-ids]
  (let [{: recording : settler} (deref state)
        now (hs.timer.secondsSinceEpoch)
        next-recording (recording-since recording bundle-ids now)
        started? (some #(not (. recording $1)) bundle-ids)
        stopped? (some #(not (. next-recording $1)) (or (keys recording) []))]
    (swap! state assoc :recording next-recording)
    (when (or started? stopped?)
      (recheck))
    (when started?
      (when settler (: settler :stop))
      (swap! state assoc :settler (hs.timer.doAfter (+ settle 0.1) recheck)))))

(fn in-use? []
  (some #(: $1 :inUse) (hs.audiodevice.allInputDevices)))

(fn sync-poller [refresh]
  "Poll while an input device is in use: another app can start recording
  without the device going into use."
  (let [{: poller} (deref state)]
    (if (and (in-use?) (not poller))
        (swap! state assoc :poller (hs.timer.doEvery poll-interval refresh))
        (and poller (not (in-use?)))
        (do
          (: poller :stop)
          (swap! state assoc :poller nil)))))

(fn bundle-ids-of [pids]
  (keep #(-?> (hs.application.applicationForPID $1) (: :bundleID)) pids))

(fn ask-helper [helper]
  "Run mic-users, HELPER, and note the apps it finds recording."
  (: (hs.task.new helper (fn [code out _]
                           (when (= code 0)
                             (update-recording (bundle-ids-of (responsible-pids out))))
                           nil)) :start))

(fn refresh []
  "Find out again which apps record."
  (if (in-use?)
      (with-helper ask-helper true)
      (update-recording []))
  (sync-poller refresh)
  nil)

(fn watch-devices []
  "Watch every input device for going into or out of use (its 'gone' event)."
  (doseq [device (or (. (deref state) :devices) [])] (: device :watcherStop))
  (let [devices (hs.audiodevice.allInputDevices)]
    (doseq [device devices]
           (: device :watcherCallback #(when (= $2 :gone) (refresh)))
           (: device :watcherStart))
    (swap! state assoc :devices devices)))

(fn start []
  "Start watching the microphones, once."
  (when (not (. (deref state) :watching?))
    (swap! state assoc :watching? true)
    ;; Built ahead, so the first call needn't wait for the compiler.
    (with-helper #nil true)
    (watch-devices)
    (hs.audiodevice.watcher.setCallback #(when (= $1 "dev#")
                                           (watch-devices)
                                           (refresh)))
    (hs.audiodevice.watcher.start)
    (refresh))
  nil)

(fn in-call? [?apps]
  "Whether an app in ?APPS, by default the video call apps and browsers, has
  been recording from the microphone for a few seconds. Starts watching the
  microphones on first use."
  (start)
  (in-call-among? (. (deref state) :recording) (or ?apps call-apps)
                  (hs.timer.secondsSinceEpoch)))

(fn recording []
  "The bundle ids of the apps recording from the microphone."
  (or (keys (. (deref state) :recording)) []))

{: in-call? : recording : call-apps : recording-since : in-call-among?}
