;; EMMS's controls (Emacs' mode keymap, Cmd-Shift-, a m e), through the JSON IPC
;; socket of the mpv EMMS started (--input-ipc-server). Play/pause and tracks go
;; through EMMS, so it keeps its playlist and paused state; volume, mute and
;; seeking go to mpv directly. Also `open`, for Cmd-SPC m a.

(require-macros :lib.clojure)
(ns mpv
  (:require [lib.minibuffer :as minibuffer]
            [emacs]
            [now-playing]
            [lib.core :refer [keep filter find-first first vals sort-by
                              reduce dec atom deref assoc dissoc update swap!]]
            [lib.string :as str]))

(def timeout 1)
(def volume-step 5)
;; Tasks and sockets in flight, so that they aren't collected.
(def pending (atom {}))

(def socket-dir (: (or (os.getenv :TMPDIR) "/tmp") :gsub "/$" ""))

(defn ipc-server
  "The socket from --input-ipc-server, else the one mpv-scripts/ipc-socket.lua
  made for PID, if any."
  [pid args]
  (or (args:match "%-%-input%-ipc%-server=(%S+)")
      (args:match "%-%-input%-ipc%-server%s+(%S+)")
      (let [socket (.. socket-dir "/mpv-" pid ".sock")]
        (when (hs.fs.attributes socket) socket))))

(defn seconds
  "Convert ps's elapsed time, [[dd-]hh:]mm:ss, to seconds."
  [etime]
  (let [(days rest) (etime:match "^(%d+)%-(.*)$")]
    (+ (* (or (tonumber days) 0) 86400)
       (reduce (fn [acc n] (+ (* acc 60) (tonumber n)))
               0
               (str.re-seq "%d+" (or rest etime))))))

(defn parse-process [line]
  (let [(pid ppid etime args)
        (line:match "^%s*(%d+)%s+(%d+)%s+(%S+)%s+(.*)$")]
    (when pid
      [(tonumber pid) {:pid (tonumber pid)
                       :ppid (tonumber ppid)
                       :age (seconds etime)
                       : args}])))

(defn parse-processes [stdout]
  (into {} (keep parse-process (str.re-seq "[^\n]+" stdout))))

(defn mpv-instances
  "The mpvs with an IPC socket among PROCS, the most recently started first."
  [procs]
  (->> (vals procs)
       (keep (fn [proc]
               (let [exe (proc.args:match "^(%S+)")
                     socket (ipc-server proc.pid proc.args)
                     parent (. procs proc.ppid)]
                 (when (and socket (= (exe:match "[^/]+$") :mpv))
                   {:pid proc.pid
                    :age proc.age
                    : socket
                    :emms? (and parent
                                (: (parent.args:lower) :find "emacs")
                                true)}))))
       (sort-by #(. $1 :age))))

(defn instances
  "Call CALLBACK with the running mpv processes that have an IPC socket, as
  {:pid :socket :emms?}, the most recently started first."
  [callback]
  (declare task)
  (def task
    (hs.task.new "/bin/sh"
                 (fn [code stdout]
                   (swap! pending dissoc task)
                   (callback (mpv-instances
                              (if (= code 0) (parse-processes stdout) {}))))
                 ;; Filtered in the shell: hs.task stalls on ps's full output.
                 ["-c" "/bin/ps -axo pid=,ppid=,etime=,args= | /usr/bin/grep -i -e mpv -e emacs"]))
  (swap! pending assoc task true)
  (: task :start))

(defn request
  "Send COMMANDS (each a list such as [\"cycle\" \"pause\"]) to the mpv at
  SOCKET and call CALLBACK with their responses, in order. A response is
  {:data :error}, or nil if mpv didn't answer within the timeout."
  [socket commands callback]
  (let [sock (hs.socket.new)
        responses {}
        state (atom {:remaining (length commands) :done false})]
    (fn finish []
      (when-not (. (deref state) :done)
        (swap! state assoc :done true)
        (let [{: timer} (deref state)]
          (when timer (: timer :stop)))
        (: sock :disconnect)
        (swap! pending dissoc sock)
        (when callback
          (callback (fcollect [i 1 (length commands)] (. responses i))))))
    (swap! pending assoc sock true)
    (: sock :setCallback
       (fn [data]
         (let [(ok msg) (pcall hs.json.decode data)
               id (and ok (= (type msg) :table) msg.request_id)]
           (when (and id (= nil (. responses id)) (<= 1 id (length commands)))
             (tset responses id {:data msg.data :error msg.error})
             (swap! state update :remaining dec)))
         (if (<= (. (deref state) :remaining) 0)
             (finish)
             (: sock :read "\n"))))
    (swap! state assoc :timer (hs.timer.doAfter timeout finish))
    (: sock :connect socket
       (fn []
         (dotimes [i (length commands)]
           (: sock :write (.. (hs.json.encode {:command (. commands (+ i 1))
                                               :request_id (+ i 1)})
                              "\n")))
         (: sock :read "\n")))))

(defn with-emms
  "Call F with the mpv that EMMS started."
  [f]
  (instances
   (fn [found]
     (if-let [instance (find-first #$1.emms? found)]
       (f instance)
       (minibuffer.message "EMMS has no mpv running")))))

(defn show-status [instance]
  (request instance.socket [["get_property" "pause"]
                            ["get_property" "idle-active"]
                            ["get_property" "media-title"]]
           (fn [[pause idle title]]
             (minibuffer.message
              (cond (or (not pause) (not idle)) "mpv isn't responding"
                    idle.data "mpv is idle"
                    :else (.. (if pause.data "Paused: " "Playing: ")
                              (or (and title title.data) "")))))))

(defn show-hud [instance]
  (now-playing.show instance request))

(defn emms
  "Evaluate FORM in Emacs, then show the status once mpv's PROPERTY changes.
  EMMS loads tracks asynchronously, so this can take a second or two."
  [form instance property]
  (fn get [callback]
    (request instance.socket [["get_property" property]]
             (fn [[response]] (callback (and response response.data)))))
  (get (fn [before]
         (fn poll [tries]
           (get (fn [now]
                  (if (or (not= now before) (= tries 0))
                      (if (= property "path")
                          (show-hud instance)
                          (show-status instance))
                      (hs.timer.doAfter 0.2 #(poll (- tries 1)))))))
         (emacs.emacsclient ["-e" form]
                            (fn [code _ stderr]
                              (if (= code 0)
                                  (poll 14)
                                  (minibuffer.message
                                   (emacs.emacsclient-failure code stderr))))))))

(defn play-or-pause
  "Play or pause EMMS."
  []
  (with-emms
   #(emms "(if emms-player-playing-p (emms-pause) (emms-start))" $1 "pause")))

(defn next-track
  "Play EMMS's next track, then show Now Playing."
  []
  (with-emms #(emms "(emms-next)" $1 "path")))

(defn prev-track
  "Play EMMS's previous track, then show Now Playing."
  []
  (with-emms #(emms "(emms-previous)" $1 "path")))

(defn change-volume [delta]
  (with-emms
   (fn [instance]
     (request instance.socket [["add" "volume" delta]
                               ["get_property" "volume"]]
              (fn [[_ volume]]
                (minibuffer.message
                 (if (and volume (= volume.error :success))
                     (string.format "EMMS volume: %d%%" volume.data)
                     "mpv isn't responding")))))))

(defn clock [seconds]
  (let [s (math.floor (or seconds 0))]
    (if (>= s 3600)
        (string.format "%d:%02d:%02d" (// s 3600) (// (% s 3600) 60) (% s 60))
        (string.format "%d:%02d" (// s 60) (% s 60)))))

(defn seek
  "Seek EMMS's track SECONDS forward (negative: backward)."
  [seconds]
  (with-emms
   (fn [instance]
     (fn report []
       (request instance.socket [["get_property" "time-pos"]
                                 ["get_property" "duration"]]
                (fn [[pos duration]]
                  (minibuffer.message
                   (.. "EMMS: " (clock (and pos pos.data))
                       (if (and duration (= (type duration.data) :number))
                           (.. " / " (clock duration.data))
                           ""))))))
     (request instance.socket [["seek" seconds "relative"]]
              (fn [[seeked]]
                (cond (not seeked) (minibuffer.message "mpv isn't responding")
                      (not= seeked.error :success) (minibuffer.message "Nothing to seek in")
                      (now-playing.visible?) (show-hud instance)
                      ;; mpv seeks asynchronously; time-pos is stale right after.
                      :else (hs.timer.doAfter 0.15 report)))))))

(defn seek-forward
  "Seek EMMS 10 seconds forward."
  []
  (seek 10))

(defn seek-backward
  "Seek EMMS 10 seconds backward."
  []
  (seek -10))

(defn seek-forward-more
  "Seek EMMS a minute forward."
  []
  (seek 60))

(defn seek-backward-more
  "Seek EMMS a minute backward."
  []
  (seek -60))

(defn volume-up
  "Raise the volume of EMMS's mpv."
  []
  (change-volume volume-step))

(defn volume-down
  "Lower the volume of EMMS's mpv."
  []
  (change-volume (- volume-step)))

(defn mute
  "Mute or unmute EMMS's mpv."
  []
  (with-emms
   (fn [instance]
     (request instance.socket [["cycle" "mute"] ["get_property" "mute"]]
              (fn [[_ muted]]
                (minibuffer.message
                 (cond (not (and muted (= muted.error :success)))
                       "mpv isn't responding"
                       muted.data "EMMS muted"
                       :else "EMMS unmuted")))))))

(defn show-now-playing
  "Show the Now Playing HUD (album art, title, artist, album, progress), or
  hide it if it is showing."
  []
  (if (now-playing.visible?)
      (now-playing.hide)
      (with-emms show-hud)))

(def executables ["/opt/homebrew/bin/mpv" "/usr/local/bin/mpv"
                  (.. "/etc/profiles/per-user/" (os.getenv :USER) "/bin/mpv")
                  "/run/current-system/sw/bin/mpv"])

(defn executable
  "The mpv binary, if installed."
  []
  (find-first #(hs.fs.attributes $1) executables))

(defn players
  "Running mpvs that can show video: all but audio-only ones, like EMMS's and
  the radio's (--no-video)."
  []
  (filter (fn [app]
            (and (or (= (: app :bundleID) :io.mpv) (= (: app :name) :mpv))
                 (not (: (hs.execute (.. "/bin/ps -o args= -p " (: app :pid)))
                         :find "--no-video" 1 true))))
          (hs.application.runningApplications)))

(defn show
  "Focus APP's window, or activate APP: macOS then switches to the Space of its
  window, which it can't open on a full screen Space."
  [app]
  (let [window (find-first #(: $1 :isStandard) (: app :allWindows))]
    (if window
        (: window :focus)
        (: app :activate true))
    window))

(defn await-window
  "Show the window of the mpv with PID once it has opened it."
  [pid]
  (fn check [tries]
    ;; Not applicationForPID: it logs an error until mpv has registered.
    (let [app (find-first #(= (: $1 :pid) pid)
                          (hs.application.runningApplications))]
      (when (and (not (and app (show app))) (> tries 0))
        (hs.timer.doAfter 0.15 #(check (- tries 1))))))
  (check 29))

(defn open
  "Show mpv's window, else open mpv's idle window, to drop files or URLs on."
  []
  (let [player (first (players))
        path (executable)]
    (cond player (show player)
          (not path) (minibuffer.message "mpv is not installed")
          ;; Detached, so it outlives a Hammerspoon reload.
          :else (: (hs.task.new "/bin/sh"
                                (fn [_ out]
                                  (let [pid (tonumber (out:match "%d+"))]
                                    (when pid (await-window pid))))
                                ["-c" (.. "nohup '" path "' --player-operation-mode=pseudo-gui"
                                          " >/dev/null 2>&1 & echo $!")])
                   :start))))

;; Commands for Emacs' mode keymap (config.fnl), which runs them with the app.
(def commands
       {:emms.play-or-pause {:title "Play or pause EMMS" :fn #(play-or-pause)}
        :emms.next {:title "EMMS's next track" :fn #(next-track)}
        :emms.previous {:title "EMMS's previous track" :fn #(prev-track)}
        :emms.seek-forward {:title "Seek 10 seconds forward" :fn #(seek-forward)}
        :emms.seek-backward {:title "Seek 10 seconds backward" :fn #(seek-backward)}
        :emms.seek-forward-more {:title "Seek a minute forward" :fn #(seek-forward-more)}
        :emms.seek-backward-more {:title "Seek a minute backward" :fn #(seek-backward-more)}
        :emms.volume-up {:title "Raise mpv's volume" :fn #(volume-up)}
        :emms.volume-down {:title "Lower mpv's volume" :fn #(volume-down)}
        :emms.mute {:title "Mute or unmute mpv" :fn #(mute)}
        :emms.now-playing {:title "Now Playing HUD" :fn #(show-now-playing)}})

{: play-or-pause
 : seek
 : seek-forward
 : seek-backward
 : seek-forward-more
 : seek-backward-more
 : show-now-playing
 : prev-track
 : next-track
 : volume-up
 : volume-down
 : mute
 : open
 : executable
 : commands
 : instances
 : request}
