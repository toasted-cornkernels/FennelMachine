"
Calls, decided by a small Datalog program (lib/datalog.fnl) over what the
microphones and cameras are doing and which apps play and record.

A call app (FaceTime, Zoom, Teams, Slack, ...) that has recorded for `settle`
seconds starts a call, which leaves out a voice message. A browser needs more,
or dictation on a web page would count: a camera on as well, or, for a call
without video, playing sound as it records with a call site (Meet, Teams,
Zoom, ...) open in one of its tabs. Once started, the call goes on as long as a
call app or browser records or a camera is on, so muting with the camera on
doesn't end it.

bin/mic-users.swift lists the processes recording and playing, each by the
app responsible for it, so that a browser's WebKit processes count as the
browser. It runs when a microphone goes into or out of use, and every few
seconds while one is; a camera going on or off, or a recording reaching
`settle` seconds, decides again. When the answer changes, hooks are rechecked,
so a global minor mode such as config.fnl's Call can hold Do Not Disturb.
"

(require-macros :lib.clojure)
(local {: atom
        : deref
        : swap!
        : assoc
        : map
        : keep
        : keys
        : some
        : reduce
        : concat
        : flatten
        : filter
        : distinct
        : boolean} (require :lib.core))

(local str (require :lib.string))
(local datalog (require :lib.datalog))
(local swift (require :lib.swift))
(local {: host} (require :safari))

(local log (hs.logger.new :calls.fnl :info))

(local settle 3)
(local poll-interval 5)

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
                  :com.amazon.Amazon-Chime])

(local browsers [:com.apple.Safari
                 :org.mozilla.firefox
                 :com.google.Chrome
                 :company.thebrowser.Browser
                 :com.microsoft.edgemac
                 :com.brave.Browser])

(local call-sites [:meet.google.com
                   :teams.microsoft.com
                   :teams.live.com
                   :teams.cloud.microsoft
                   :zoom.us
                   :app.slack.com
                   :discord.com
                   :whereby.com
                   :meet.jit.si
                   :webex.com
                   :facetime.apple.com
                   :chime.aws])

;; Firefox can't list its tabs' addresses, so the titles of its windows, each
;; its current tab's, are matched instead.
(local call-titles ["Meet - "
                    "Meet – "
                    "Microsoft Teams"
                    :Zoom
                    :Slack
                    :Discord
                    :Whereby
                    "Jitsi Meet"
                    :Webex
                    :FaceTime
                    "Amazon Chime"])

;; :recording maps the bundle ids of the apps recording to when they started
;; and :playing lists those playing; :call? is the last decision. :devices and
;; :cameras are watched, :poller polls while a microphone is in use and
;; :settler decides again once a new recording has lasted `settle` seconds.
(local state (atom {:recording {}
                    :playing []
                    :call? false
                    :devices nil
                    :cameras nil
                    :poller nil
                    :settler nil
                    :watching? false}))

(local with-helper
       (swift.builder {:name :mic-users
                       :unavailable #(log.w "can't tell which apps record:" $1)}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Call sites
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn on-call-site? [address]
  "Whether ADDRESS is on one of the `call-sites` or a subdomain of one."
  (let [h (host address)]
    (boolean (and h (some #(or (= h $1) (str.ends-with? h (.. "." $1)))
                          call-sites)))))

(fn tab-addresses [bundle-id]
  "The addresses of the tabs of BUNDLE-ID, Safari or a Chromium browser."
  (let [(ok? urls) (hs.osascript.applescript (.. "with timeout of 2 seconds
tell application id "
                                                 (hs.inspect bundle-id)
                                                 " to get URL of every tab of every window
end timeout"))]
    (if (and ok? (= (type urls) :table))
        (filter #(= (type $1) :string) (flatten urls))
        [])))

(fn call-site-open? [bundle-id]
  "Whether the browser BUNDLE-ID shows a call site in one of its tabs."
  (if (= bundle-id :org.mozilla.firefox)
      (boolean (some #(let [title (or (: $1 :title) "")]
                        (some #(str.includes? title $1) call-titles))
                     (or (-?> (hs.application.get bundle-id) (: :allWindows))
                         [])))
      (boolean (some on-call-site? (tab-addresses bundle-id)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The program
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn rules [call-site-open?]
  "Whether there's a [:call], with (CALL-SITE-OPEN? browser) telling whether a
  browser shows a call site. It's asked only for a browser playing and
  recording without a camera on. The facts each time are [:call-app app],
  [:browser app], [:recording app since], [:playing app], [:now t],
  [:camera-on] and [:was-call], when the answer was yes the time before."
  [[[:settled :?app]
    [:recording :?app :?since]
    [:now :?now]
    [#(>= (- $1 $2) settle) :?now :?since]]
   [[:mic-call-by :?app] [:settled :?app] [:call-app :?app]]
   [[:mic-call-by :?app] [:settled :?app] [:browser :?app]]
   [[:duplex :?app] [:recording :?app "_"] [:playing :?app]]
   [[:audio-only-call :?app]
    [:mic-call-by :?app]
    [:browser :?app]
    [:not [:camera-on]]
    [:duplex :?app]
    [call-site-open? :?app]]
   ;; A call starts with a call app on the microphone, a browser on the
   ;; microphone with a camera on, or a browser on a call without video,
   [[:call] [:mic-call-by :?app] [:call-app :?app]]
   [[:call] [:mic-call-by :?app] [:browser :?app] [:camera-on]]
   [[:call] [:audio-only-call "_"]]
   ;; and goes on while either the microphone or a camera is.
   [[:call] [:was-call] [:mic-call-by "_"]]
   [[:call] [:was-call] [:camera-on]]])

(fn theory-with [call-site-open?]
  "The theory of `rules`, with CALL-SITE-OPEN?, and the call apps and browsers."
  (datalog.with-facts (datalog.theory (rules call-site-open?))
    (concat (map #[:call-app $1] call-apps) (map #[:browser $1] browsers))))

(local theory (theory-with call-site-open?))

(fn call? [theory {: recording : playing : now : camera-on? : was-call?}]
  "Whether THEORY, from `theory-with`, proves a call when RECORDING maps the
  bundle ids of the apps recording to when they started, PLAYING lists the
  apps playing, it's NOW, CAMERA-ON? tells whether a camera is on and
  WAS-CALL? whether there was a call before."
  (datalog.holds? (datalog.with-facts theory
                    (concat (map (fn [[app since]]
                                   [:recording app since])
                                 recording)
                            (map #[:playing $1] playing) [[:now now]]
                            (if camera-on? [[:camera-on]] [])
                            (if was-call? [[:was-call]] [])))
                  [:call]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Watching
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn recording-since [previous bundle-ids now]
  "The map of BUNDLE-IDS to when each started recording: when PREVIOUS has it,
  or NOW."
  (reduce #(assoc $1 $2 (or (. previous $2) now)) {} bundle-ids))

(fn parse-processes [output]
  "mic-users' OUTPUT as {:pid :input? :output?} tables, by responsible pid. A
  line with only the two pids, from a build before it told playing apart,
  records."
  (keep #(let [(pid _ input output) (string.match $1
                                                  "^(%d+)\t(%d+)\t?(%d?)\t?(%d?)")]
           (when pid
             {:pid (tonumber pid)
              :input? (or (= input :1) (= input ""))
              :output? (= output :1)})) (str.split output "\n")))

(fn camera-on? []
  (boolean (some #(: $1 :isInUse) (hs.camera.allCameras))))

(fn in-use? []
  (some #(: $1 :inUse) (hs.audiodevice.allInputDevices)))

(fn decide []
  "Decide again whether there's a call, and recheck hooks when that changes."
  (let [{: recording : playing :call? was-call?} (deref state)
        now-call? (call? theory {: recording
                                 : playing
                                 :now (hs.timer.secondsSinceEpoch)
                                 :camera-on? (camera-on?)
                                 : was-call?})]
    (when (not= now-call? was-call?)
      (swap! state assoc :call? now-call?)
      (log.i (if now-call? "a call started" "the call ended"))
      ((. (require :lib.modes) :recheck-hooks)))
    nil))

(fn update-audio [processes]
  "Note which apps record and play, from PROCESSES, and decide again."
  (let [bundle-of #(-?> (hs.application.applicationForPID (. $1 :pid))
                        (: :bundleID))
        recorders (distinct (keep #(when (. $1 :input?) (bundle-of $1))
                                  processes))
        players (distinct (keep #(when (. $1 :output?) (bundle-of $1))
                                processes))
        {: recording : settler} (deref state)
        started? (some #(not (. recording $1)) recorders)]
    (swap! state assoc :recording
           (recording-since recording recorders (hs.timer.secondsSinceEpoch))
           :playing players)
    (when started?
      (when settler (: settler :stop))
      (swap! state assoc :settler (hs.timer.doAfter (+ settle 0.1) decide)))
    (decide)))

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

(fn ask-helper [helper]
  "Run mic-users, HELPER, and note the apps it finds recording and playing."
  (: (hs.task.new helper (fn [code out _]
                           (when (= code 0)
                             (update-audio (parse-processes out)))
                           nil)) :start))

(fn refresh []
  "Find out again which apps record and play."
  (if (in-use?)
      (with-helper ask-helper true)
      (update-audio []))
  (sync-poller refresh)
  nil)

(fn watch [key all on-change]
  "Watch each of (ALL), stored under KEY, for going into or out of use (its
  'gone' event), calling ON-CHANGE."
  (doseq [device (or (. (deref state) key) [])]
         (if (= key :cameras) (: device :stopPropertyWatcher)
             (: device :watcherStop)))
  (let [devices (all)]
    (doseq [device devices]
           (if (= key :cameras)
               (doto device
                 (: :setPropertyWatcherCallback
                    #(when (= $2 :gone) (on-change)))
                 (: :startPropertyWatcher))
               (doto device
                 (: :watcherCallback #(when (= $2 :gone) (on-change)))
                 (: :watcherStart))))
    (swap! state assoc key devices)))

(fn start []
  "Start watching the microphones and cameras, once."
  (when (not (. (deref state) :watching?))
    (swap! state assoc :watching? true)
    ;; Built ahead, so the first call needn't wait for the compiler.
    (with-helper #nil true)
    (watch :devices hs.audiodevice.allInputDevices refresh)
    (watch :cameras hs.camera.allCameras decide)
    (hs.audiodevice.watcher.setCallback #(when (= $1 "dev#")
                                           (watch :devices
                                                  hs.audiodevice.allInputDevices
                                                  refresh)
                                           (refresh)))
    (hs.audiodevice.watcher.start)
    (hs.camera.setWatcherCallback #(do
                                     (watch :cameras hs.camera.allCameras
                                            decide)
                                     (decide)))
    (hs.camera.startWatcher)
    (refresh))
  nil)

(fn in-call? []
  "Whether there's a call, as `rules` decide. Starts watching the microphones
  and cameras on first use."
  (start)
  (. (deref state) :call?))

(fn recording []
  "The bundle ids of the apps recording from the microphone."
  (or (keys (. (deref state) :recording)) []))

{: in-call?
 : recording
 : call-apps
 : browsers
 : rules
 : theory-with
 : call?
 : recording-since
 : on-call-site?
 : call-site-open?
 : parse-processes}
