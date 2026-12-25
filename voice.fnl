"
Microphone recording for the local voice interface.

Emacs can't get microphone access on macOS (the Homebrew Emacs.app is unsigned,
so TCC denies it without asking), while Hammerspoon.app is signed with the
audio-input entitlement. So Hammerspoon records and Emacs drives it over hs.ipc:

  hs -c 'return require(\"voice\").start()'
  hs -c 'return require(\"voice\").stop()'   -- path of the finished WAV

Emacs transcribes its own recordings; the global client here (`dictate', on
Ctrl-Cmd-L) transcribes and pastes into whatever app is in front, handing
over to Emacs's voice-dictate when Emacs is. Both go through the same learned
corrections (`correct', `remember'), kept in ~/.local/share/voice/, and
dictation carries out spoken markers (\"new line\", \"question mark\",
\"scratch that\", \"backspace\"; `markers'). While dictating, \"stop/pause/resume
dictation\" are listened for (see Spoken controls), and the text shows as it's
said, in the HUD and for Emacs in the buffer (see Live dictation).
`correct-dictation' fixes a word of the last global dictation in place (via
Accessibility; else it copies the fixed text) and remembers the fix.

Text comes in as hs arguments, never spliced into Lua code:

  hs -c 'return require(\"voice\").correct(_cli.args[2], _cli.args[3])' -- TEXT LANG

Everything runs against whisper-server on 127.0.0.1, and nothing happens unless
~/.config/voice/config.json exists, which Nix writes only on the personal Macs.
"
(require-macros :lib.clojure)
(ns voice
  (:require [lib.core :refer [atom deref reset! swap! inc assoc conj conj! vec
                              drop map mapcat find-first filter-keys keep-indexed
                              index-of]]
            [lib.voice-text :as vt]
            [lib.voice-audio :as va]
            [lib.voice-stream :as vs]
            [lib.minibuffer :as minibuffer]
            [voice-hud :as hud]))

(def log (hs.logger.new "voice.fnl" "warning"))

(def home (os.getenv "HOME"))
(def config-file (.. home "/.config/voice/config.json"))
(def data-dir (.. home "/.local/share/voice"))
(def corrections-file (.. data-dir "/corrections.json"))
(def curl "/usr/bin/curl")
(def max-seconds 300)
;; Listening for spoken controls: how much to transcribe, and what counts as sound
(def listen-seconds 3)
(def loud-db -50)
(def control-prompts
       {:en "Stop dictation. Pause dictation. Resume dictation."
        :ko "받아쓰기 중지, 받아쓰기 일시 중지, 받아쓰기 계속"
        :ja "音声入力終了、音声入力一時停止、音声入力再開"})

(defn enabled? []
  (not= nil (hs.fs.attributes config-file)))

(defn find-ffmpeg []
  (find-first #(hs.fs.attributes $1)
              [(.. "/etc/profiles/per-user/" (os.getenv "USER") "/bin/ffmpeg")
               "/run/current-system/sw/bin/ffmpeg"
               "/opt/homebrew/bin/ffmpeg"
               "/usr/local/bin/ffmpeg"]))

;; The running recording: {:task hs.task :path string :ready? boolean}, and
;; for dictation, what listening for spoken controls needs: see `start'.
(def current (atom nil))

(defn recording? []
  (let [rec (deref current)]
    (and rec (rec.task:isRunning))))

(defn levels
  "Feed the microphone levels in ffmpeg's output CHUNK to the HUD. Chunks
can end mid-line, so the rest waits for the next one."
  [rec chunk]
  (let [buffered (.. (or rec.pending "") chunk)
        cut (or (buffered:match ".*()\n") 1)]
    (set rec.pending (buffered:sub cut))
    (each [db (: (buffered:sub 1 (- cut 1)) :gmatch "RMS_level=(%S+)")]
      (let [db (or (tonumber db) (- math.huge))]
        (when (> db loud-db)
          (let [now (hs.timer.secondsSinceEpoch)]
            ;; How long the sound has gone on, in tenths, short gaps and all
            (set rec.loud-count (if (and rec.loud-at (< (- now rec.loud-at) 0.3))
                                    (+ 1 (or rec.loud-count 0))
                                    1))
            (set rec.loud-at now)))
        (hud.level db)))))

;; Corrections ======================================

(defn read-corrections []
  (or (and (hs.fs.attributes corrections-file) (hs.json.read corrections-file))
      {}))

(defn correct
  "TEXT with the learned corrections for LANGUAGE (or all, for auto) applied."
  [text language]
  (vt.correct (or text "") (read-corrections) (or language :auto)))

(defn replace
  "TEXT with whole-word HEARD replaced by MEANT."
  [text heard meant]
  (vt.replace (or text "") (or heard "") (or meant "")))

(defn remember
  "From now on, correct HEARD to MEANT in LANGUAGE (guessed from HEARD if auto).
Returns the language it went under."
  [language heard meant]
  (let [language (if (or (= language nil) (= language :auto))
                     (vt.language-of heard)
                     language)
        corrections (read-corrections)
        ;; The same word in another case replaces the old entry.
        entries (-> (filter-keys (fn [old] (not= (old:lower) (heard:lower)))
                                 (. corrections language))
                    (assoc heard meant))]
    (doseq [dir [(.. home "/.local") (.. home "/.local/share") data-dir]]
      (when (not (hs.fs.attributes dir))
        (hs.fs.mkdir dir)))
    (if (hs.json.write (assoc corrections language entries)
                       corrections-file true true)
        language
        (.. "error: couldn't write " corrections-file))))

;; Language ==========================================

(defn config []
  (and (enabled?) (hs.json.read config-file)))

(defn language
  "The language to transcribe as, shared with Emacs."
  []
  (or (hs.settings.get :voice.language) :en))

(defn set-language [lang]
  (hs.settings.set :voice.language lang)
  lang)

(defn languages []
  (let [cfg (or (config) {})]
    (conj (vec (or cfg.languages [])) :auto)))

;; Spoken controls ======================================
;; While dictating, a small whisper model (the config's listener) transcribes
;; the last few seconds whenever there has been sound, for "stop dictation",
;; "pause dictation" and "resume dictation" (and in Korean and Japanese).
;; Paused stretches are still recorded, to hear "resume", but left out of the
;; audio that `stop' returns.

(defn listener-endpoint
  "The listener's endpoint; FOR-HINTS, the config's larger model for short
commands, if it has one."
  [?for-hints]
  (let [cfg (config)]
    (or (and ?for-hints (?. cfg :hints)) (?. cfg :listener))))

(defn pause-recording [rec]
  (when (not rec.paused)
    (when-let [at (va.data-size rec.path)]
      (table.insert rec.ranges [rec.active-from at])
      (set rec.paused true)
      (hud.set-phase :paused))))

(defn resume-recording [rec]
  (when rec.paused
    (set rec.active-from (or (va.data-size rec.path) rec.active-from))
    (set rec.paused false)
    (hud.set-phase :listening)))

(defn heard-control [rec control]
  (when (= (deref current) rec)
    (case control
      :pause (pause-recording rec)
      :resume (resume-recording rec)
      :stop (when (not rec.stopping)
              (set rec.stopping true)
              (rec.on-stop)))))

(def curl-configs (atom 0))

(defn curl-quote [s]
  (.. "\"" (-> s (: :gsub "\\" "\\\\") (: :gsub "\"" "\\\"")
                (: :gsub "\n" "\\n") (: :gsub "\r" "\\r") (: :gsub "\t" "\\t"))
      "\""))

(defn curl-task
  "An hs.task running curl with ARGS, whose --form-string fields go in a config
file instead: hs.task hands arguments over decomposed (NFD), 설 as ᄉ ᅥ ᆯ and
バ as ハ and ゙, which whisper takes for other words. The file goes once
curl's done."
  [callback args]
  (swap! curl-configs inc)
  (let [path (string.format "%svoice-%s-%d.curl" (hs.fs.temporaryDirectory)
                            (os.date "%Y%m%d-%H%M%S") (deref curl-configs))
        argv ["--config" path]
        lines []]
    (loop [i 1]
      (when (<= i (length args))
        (if (= (. args i) "--form-string")
            (do (conj! lines (.. "form-string = " (curl-quote (. args (+ i 1)))))
                (recur (+ i 2)))
            (do (conj! argv (. args i))
                (recur (+ i 1))))))
    (with-open [f (io.open path :w)]
      (f:write (table.concat lines "\n") "\n"))
    (hs.task.new curl
                 (fn [...]
                   (os.remove path)
                   (callback ...))
                 argv)))

(defn check-tail
  "Transcribe the last few seconds of REC with the listener, and act on a
spoken control at their end."
  [rec]
  (let [lang (or (hs.settings.get :voice.language) :en)
        out (.. rec.path ".tail.wav")]
    (when (va.tail rec.path listen-seconds out)
      (let [task (curl-task
                  
                  (fn [code stdout _]
                    (os.remove out)
                    (set rec.checking nil)
                    (let [(ok json) (pcall hs.json.decode (or stdout ""))]
                      (when (and (= code 0) ok (= (type json) :table)
                                 (= (type json.text) :string))
                        (when-let [control (vt.voice-control (vt.clean json.text))]
                          (heard-control rec control)))))
                  ["--silent" "--noproxy" "*" "--max-time" "10"
                   "-F" (.. "file=@" out)
                   "--form-string" (.. "language=" lang)
                   "--form-string" (.. "prompt=" (or (. control-prompts lang) ""))
                   "-F" "response_format=json"
                   rec.listener])]
        (if (task:start)
            (set rec.checking task)
            (os.remove out))))))

(defn listen-tick
  "Check again if there has been sound since the last check began, in the
last few seconds."
  [rec]
  (let [now (hs.timer.secondsSinceEpoch)]
    (when (and (= (deref current) rec) rec.ready? (not rec.checking) (not rec.stopping)
               rec.loud-at (> rec.loud-at (or rec.checked-at 0))
               (< (- now rec.loud-at) listen-seconds))
      (set rec.checked-at now)
      (check-tail rec))))

(defn stop-listening [rec]
  (when rec.listen-timer (rec.listen-timer:stop))
  (when rec.checking (rec.checking:terminate))
  (when rec.live (set rec.live.done true)))

(defn emacs-spoken-stop []
  ((. (require :emacs) :emacsclient)
   ["-e" "(when (fboundp 'voice-spoken-stop) (voice-spoken-stop))"]
   (fn [] nil)))

;; Live dictation ======================================
;; With live on, the listener instead transcribes the recording's growing tail
;; over and over (lib/voice-stream), so the text comes in as it's said: in the
;; HUD, and for Emacs into the buffer (voice.el's voice--live). Spoken controls
;; are heard in the same passes. The text is the small model's; the full one
;; still transcribes the whole recording at the end.

(def live-step 0.5) ; seconds of new audio before the next pass
(def pause-keep 4) ; seconds kept while paused, to hear "resume dictation"
(def bytes-per-second 32000)

(defn elisp-string
  "S as an Elisp string of ASCII only: emacsclient's arguments come through
hs.task decomposed (NFD), Hangul as loose jamo."
  [s]
  (.. "\""
      (-> s
          (: :gsub "\\" "\\\\")
          (: :gsub "\"" "\\\"")
          (: :gsub utf8.charpattern
             #(let [c (utf8.codepoint $1)]
                (if (< c 128) $1
                    (< c 65536) (string.format "\\u%04X" c)
                    (string.format "\\U%08X" c)))))
      "\""))

(defn push-emacs
  "Send LIVE's latest text to Emacs, one emacsclient at a time."
  [live]
  (if live.pushing
      (set live.dirty true)
      (do (set live.pushing true)
          (set live.dirty false)
          ((. (require :emacs) :emacsclient)
           (let [f (if live.commands "voice--live-command" "voice--live")]
             ["-e" (.. "(when (fboundp '" f ") (" f " "
                       (elisp-string live.text) " " (elisp-string live.preview) "))")])
           (fn []
             (set live.pushing false)
             (when (and live.dirty (not live.done))
               (push-emacs live)))))))

(defn live-render
  "Show what's been heard so far: the committed text with its markers carried
out, except an unfinished marker at its end (\"question\" might become \"?\"),
which goes with the words still pending to the preview. A spoken command
is shown as heard."
  [rec]
  (let [live rec.live
        st live.stream
        raw (vs.committed-text st)
        cut (and (not live.commands) (vt.pending-marker raw))
        done-part (if cut (raw:sub 1 (- cut 1)) raw)
        held (if cut (raw:sub cut) "")
        text (if live.commands
                 (vt.clean done-part)
                 (vt.markers (correct (vt.clean done-part) live.language)))
        pending (.. held (vs.tentative-text st))
        ;; Keep the space before the pending words, if any.
        preview (.. (if (and (pending:match "^%s") (not= text "")) " " "")
                    (vt.clean pending))]
    (when (or (not= text live.text) (not= preview live.preview))
      (set live.text text)
      (set live.preview preview)
      (hud.live text preview)
      (when live.emacs (push-emacs live)))))

(defn live-control
  "Act on a spoken control at the end of what's been said since the last one.
Only dictation has them."
  [rec words]
  (let [live rec.live
        st live.stream
        said (if rec.paused
                 (table.concat (map #$1.word words))
                 (.. (table.concat (map #$1.text
                                        (drop live.control-mark st.committed)))
                     (vs.tentative-text st)))
        control (and rec.on-stop (vt.voice-control (vt.clean said)))]
    (when control
      (set live.control-mark (length st.committed))
      (when (= control :resume)
        (vs.restart st (/ (or (va.data-size rec.path) 0) bytes-per-second)))
      (when (= control :pause)
        (vs.restart st st.buffer-start))
      (heard-control rec control))))

(defn live-pass
  "Transcribe REC's buffer up to UPTO bytes, then take in the words."
  [rec upto]
  (let [live rec.live
        st live.stream
        from (* 2 (math.floor (* st.buffer-start 16000)))
        now (/ upto bytes-per-second)
        out (.. rec.path ".live.wav")
        vocabulary (vt.prompt (?. (config) :vocabulary live.language) live.language)
        context (vt.clean (vs.prompt st))]
    (when (va.splice rec.path [[from upto]] out)
      (let [started (hs.timer.secondsSinceEpoch)
            task (curl-task
                  
                  (fn [code stdout _]
                    (os.remove out)
                    (set rec.checking nil)
                    (let [(ok json) (pcall hs.json.decode (or stdout ""))]
                      (when (and (= (deref current) rec) (not rec.stopping) (= code 0)
                                 ok (= (type json) :table))
                        (let [words (mapcat vs.segment-words (or json.segments []))]
                          (if rec.paused
                              (live-control rec words)
                              (do (vs.update st words now
                                             (or (not rec.loud-at)
                                                 (> (- started rec.loud-at) 1)))
                                  (live-control rec words)
                                  (when (and (= (deref current) rec) (not rec.paused)
                                             (not rec.stopping))
                                    (live-render rec))))))))
                  ["--silent" "--noproxy" "*" "--max-time" "10"
                   "-F" (.. "file=@" out)
                   "--form-string" (.. "language=" live.language)
                   "--form-string" (.. "prompt=" (vt.clean (.. vocabulary " " context)))
                   "-F" "response_format=verbose_json"
                   "-F" "temperature_inc=0"
                   "-F" (.. "audio_ctx=" (+ 64 (math.ceil (* 50 (- now st.buffer-start)))))
                   rec.listener])]
        (if (task:start)
            (set rec.checking task)
            (os.remove out))))))

(defn live-tick
  "Start the next pass once there's enough new audio, and the last is done."
  [rec]
  (let [live rec.live
        st live.stream
        upto (and (= (deref current) rec) rec.ready? (not rec.checking) (not rec.stopping)
                  (va.data-size rec.path))
        now (and upto (/ upto bytes-per-second))
        wall (hs.timer.secondsSinceEpoch)]
    (when (and now (>= (- now live.passed-at) live-step))
      (when (and rec.paused (> (- now st.buffer-start) pause-keep))
        (vs.restart st (- now pause-keep)))
      ;; Nothing heard lately and nothing pending: no need to ask whisper.
      (if (and (or (not rec.loud-at) (> (- wall rec.loud-at) 1.5))
               (= 0 (length st.previous)))
          (do (vs.idle st now)
              (set live.passed-at now))
          (do (set live.passed-at now)
              (live-pass rec upto))))))

(defn sweep
  "Delete recordings left behind by a crash or reload, and curl configs: anything
of ours in the temporary directory untouched for 15 minutes, past any recording
(5 at most) and its transcription (5 more)."
  []
  (let [dir (hs.fs.temporaryDirectory)
        cutoff (- (os.time) (* 15 60))]
    (each [name (hs.fs.dir dir)]
      (when (or (name:match "^voice%-%d+%-%d+.*%.wav$")
                (name:match "^voice%-%d+%-%d+.*%.curl$"))
        (let [file (.. dir name)
              modified (hs.fs.attributes file :modification)]
          (when (and modified (< modified cutoff))
            (os.remove file)))))))

;; For testing: a WAV to play in real time instead of the microphone, until reload.
(def test-input (atom nil))

(defn input-args
  "ARGS for ffmpeg, recording from `test-input' if that's set."
  [args]
  (let [input (deref test-input)]
    (if (not input) args
        (let [at (index-of #(= $1 "avfoundation") args)]
          (keep-indexed (fn [i a]
                          (cond (= i (- at 1)) "-re"
                                (= i at) nil
                                (= i (+ at 2)) input
                                :else a))
                        args)))))

(defn start
  "Start recording 16 kHz mono from the default input, showing the HUD with
HINT on how to stop (and CANCEL-HINT on how to cancel while transcribing).
For dictation, LISTEN says how a spoken \"stop dictation\" stops it: a
function, or \"emacs\" for voice.el's; pause and resume are handled here.
LIVE (\"live\", or \"emacs\" to also send it to voice.el) shows the text
as it's said; \"commands\" sends a spoken command to voice.el as it's said,
for its hints. ?LANGUAGE is the one the HUD shows, if not dictation's.
Returns \"ok\" or an error message."
  [hint cancel-hint listen live ?language]
  (let [ffmpeg (find-ffmpeg)]
    (if (not (enabled?)) "error: voice isn't set up on this machine"
        (recording?) "error: already recording"
        (not ffmpeg) "error: ffmpeg not found"
        (let [_ (sweep)
              path (.. (hs.fs.temporaryDirectory) "voice-"
                       (os.date "%Y%m%d-%H%M%S") ".wav")
              on-stop (if (= listen "emacs") emacs-spoken-stop
                          (= (type listen) :function) listen)
              commands? (= live "commands")
              rec {: path :ready? false : on-stop :ranges [] :active-from 0
                   :listener (and (or on-stop commands?) (listener-endpoint))}
              _ (when (and rec.listener
                           (or (= live "live") (= live "emacs") commands?))
                  (set rec.live {:stream (vs.new) :language (language)
                                 :emacs (or (= live "emacs") commands?)
                                 :commands commands? :text "" :preview ""
                                 :passed-at 0 :control-mark 0}))
              task (hs.task.new ffmpeg
                                (fn [code _ stderr]
                                  (when (and (not= code 0) (not= code 255))
                                    (log.w "ffmpeg exited" code stderr))
                                  ;; Ended by itself, at the length limit:
                                  ;; the audio waits for stop as usual.
                                  (stop-listening rec)
                                  (set rec.ended? true)
                                  (when (= (deref current) rec)
                                    (hud.set-phase :ended)))
                                ;; Opening the device takes a moment; ffmpeg's
                                ;; progress reports tell when audio arrives.
                                (fn [_ stdout _]
                                  (when (and (not rec.ready?)
                                             (stdout:match "out_time_us=[1-9]"))
                                    (set rec.ready? true)
                                    (when (= (deref current) rec)
                                      (hud.set-phase :listening)))
                                  (when (= (deref current) rec)
                                    (levels rec stdout))
                                  true)
                                (input-args
                                ["-hide_banner" "-loglevel" "error" "-nostdin"
                                 "-progress" "pipe:1" "-stats_period" "0.1"
                                 "-f" "avfoundation" "-i" ":default"
                                 "-t" (tostring max-seconds)
                                 ;; Levels for the HUD's meter, every 0.1 s
                                 ;; at 16 kHz; the audio itself is untouched.
                                 "-af" (.. "aresample=16000,asetnsamples=n=1600,"
                                           "astats=metadata=1:reset=1:"
                                           "measure_overall=RMS_level:"
                                           "measure_perchannel=none,"
                                           "ametadata=mode=print:"
                                           "key=lavfi.astats.Overall.RMS_level:"
                                           "file=/dev/stdout:direct=1")
                                 "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le"
                                 ;; Write as it comes, not in 256 KB blocks:
                                 ;; listening reads the file while it grows.
                                 "-flush_packets" "1"
                                 "-y" path]))]
          (set rec.task task)
          (reset! current rec)
          (when rec.listener
            (set rec.listen-timer
                 (if rec.live
                     (hs.timer.doEvery 0.1 #(live-tick rec))
                     (hs.timer.doEvery 0.5 #(listen-tick rec)))))
          (if (task:start)
              (do (hud.show {:language (or ?language (hs.settings.get :voice.language) :en)
                             :hint (or hint "") :cancel-hint cancel-hint
                             :live (not= nil rec.live)})
                  "ok")
              (do (reset! current nil)
                  (stop-listening rec)
                  "error: couldn't start ffmpeg"))))))

(defn ready?
  "Whether audio is being captured yet."
  []
  (if (and (recording?) (. (deref current) :ready?)) "yes" "no"))

(defn stop
  "Stop recording; returns the WAV's path, or an error message. The HUD goes,
unless KEEP-HUD: then it shows that transcription is under way."
  [keep-hud]
  (if keep-hud (hud.set-phase :transcribing) (hud.hide))
  (if (not (deref current)) "error: not recording"
      (let [rec (deref current)
            {: task : path} rec]
        (reset! current nil)
        (stop-listening rec)
        (when (task:isRunning)
          ;; SIGINT lets ffmpeg write the WAV header before exiting.
          (task:interrupt)
          (task:waitUntilExit))
        (if (not (hs.fs.attributes path)) "error: no audio was written"
            (= 0 (length rec.ranges)) path
            ;; Paused at some point: only what was said while not paused.
            (let [ranges (if rec.paused
                             (vec rec.ranges)
                             (conj rec.ranges [rec.active-from nil]))
                  out (va.splice path ranges (pick-values 1 (path:gsub "%.wav$" "-spoken.wav")))]
              (os.remove path)
              (or out "error: couldn't splice the audio"))))))

(defn cancel
  "Stop recording and discard the audio."
  []
  (let [result (stop)]
    (when (not (result:match "^error:"))
      (os.remove result))
    "ok"))

;; Short commands ======================================
;; `hear' records one short utterance, such as a hint's number, and stops by
;; itself once it's over; the config's hints model (or else the listener)
;; transcribes it.

(def heard-quiet 0.6) ; seconds of quiet that end an utterance
(def heard-min 3) ; tenths of a second of sound that make one
(def hear-timeout 10) ; seconds to wait for it to start
(def hear-max 6) ; seconds it may last
(def hearing (atom nil))

(defn stop-hearing []
  (when-let [h (deref hearing)]
    (h.timer:stop)
    (when h.task (h.task:terminate))
    (reset! hearing nil)))

(def kept (atom nil)) ; the last utterance, while it may be heard again

(defn drop-kept []
  (when-let [path (deref kept)]
    (os.remove path)
    (reset! kept nil)))

(defn transcribe
  "Post PATH to LISTENER in LANG (\"auto\" for whisper to tell), primed with
PROMPT; CALLBACK gets the text or nil. Returns the task, or nil."
  [listener path lang prompt callback]
  (let [task (curl-task
              
              (fn [code stdout _]
                (let [(ok json) (pcall hs.json.decode (or stdout ""))]
                  (callback (and ok (= code 0) (= (type json) :table)
                                 (= (type json.text) :string)
                                 (vt.clean json.text)))))
              ["--silent" "--noproxy" "*" "--max-time" "10"
               "-F" (.. "file=@" path)
               "--form-string" (.. "language=" lang)
               "--form-string" (.. "prompt=" (or prompt ""))
               "-F" "response_format=json"
               "-F" "temperature_inc=0"
               listener])]
    (when (task:start) task)))

(defn heard
  "Transcribe the utterance at PATH for H with the listener. It's kept until
the next one, or hearing's cancelled, for the callback to hear it again in
another language."
  [h path]
  (let [again (fn [lang prompt callback]
                (if (and (= (deref kept) path) (not (deref hearing)))
                    (when (not (transcribe h.listener path lang prompt callback))
                      (callback nil))
                    (callback nil)))
        task (transcribe
              h.listener path (or h.language (language)) h.prompt
              (fn [text]
                (hud.done)
                (if (= (deref hearing) h)
                    (do (reset! hearing nil)
                        (drop-kept)
                        (reset! kept path)
                        (h.callback text nil again))
                    (os.remove path))))]
    (set h.task task)
    (when (not task)
      (os.remove path)
      (hud.done)
      (reset! hearing nil)
      (h.callback nil))))

(defn hear-tick [h]
  (let [rec (deref current)
        now (hs.timer.secondsSinceEpoch)
        spoke? (and rec rec.loud-at (>= (or rec.loud-count 0) heard-min))]
    (when (and spoke? (not h.heard-from)) (set h.heard-from now))
    (cond
      (or (not rec) (not= rec h.rec)) (do (stop-hearing) (h.callback nil :gone))
        (and spoke? (or rec.ended? (> (- now rec.loud-at) heard-quiet)
                        (> (- now h.heard-from) hear-max)))
        (let [path (stop true)]
          (h.timer:stop)
          (if (path:match "^error:")
              (do (reset! hearing nil) (hud.hide) (h.callback nil))
              (heard h path)))
        (and (not spoke?) (or rec.ended? (> (- now h.started) hear-timeout)))
        (do (stop-hearing) (cancel) (h.callback nil :timeout)))))

(defn hear
  "Record one short utterance, showing HINT, and once it's over call CALLBACK
with what the listener made of it in LANGUAGE (\"auto\" to tell; dictation's
by default), primed with PROMPT, and a function to hear it again in another
language, as (again LANG PROMPT CALLBACK). Or nil and why: :timeout if nothing
was said, :gone if the recording was stopped elsewhere. Returns \"ok\" or an
error message."
  [{:keys [hint prompt language]} callback]
  (let [listener (listener-endpoint true)]
    (if (not listener) "error: no listener model configured"
        (let [result (start hint "esc to cancel" nil nil language)]
          (if (result:match "^error:") result
              (let [h {: callback : prompt : language : listener :rec (deref current)
                       :started (hs.timer.secondsSinceEpoch)}]
                (stop-hearing)
                (drop-kept)
                (reset! hearing h)
                (set h.timer (hs.timer.doEvery 0.1 #(when (= (deref hearing) h)
                                                      (hear-tick h))))
                "ok"))))))

(defn cancel-hearing
  "Stop listening for a short command, if it is, throwing it away."
  []
  (drop-kept)
  (when-let [h (deref hearing)]
    (stop-hearing)
    (let [rec (deref current)]
      (when (and rec (= rec h.rec)) (cancel)))
    (hud.hide)))

;; Global client ======================================

;; The dictation in flight: {:phase :starting|:listening|:transcribing
;;                           :app :window :language :task :timer}
(def dictation (atom nil))
(def escape (atom nil))
(def paused-emms (atom false))

(defn say [msg]
  (minibuffer.message msg))

(defn emacs-running? []
  (not= nil (hs.application.find "org.gnu.Emacs" true)))

(defn emacs-media
  "Pause or resume EMMS via voice.el, if Emacs runs; its music would end up in
the transcript otherwise."
  [form]
  (when (emacs-running?)
    ((. (require :emacs) :emacsclient)
     ["-e" (.. "(when (require 'voice nil t) " form ")")]
     (fn [] nil))))

(defn finish []
  (when-let [timer (?. (deref dictation) :timer)]
    (timer:stop))
  (when-let [hotkey (deref escape)]
    (hotkey:disable))
  (when (deref paused-emms)
    (reset! paused-emms false)
    (emacs-media "(voice--resume-media)"))
  (reset! dictation nil)
  (hud.hide))

(defn same-place? [d]
  (let [app (hs.application.frontmostApplication)
        window (hs.window.focusedWindow)]
    (and app d.app (= (app:pid) (d.app:pid))
         (= (and window (window:id)) (and d.window (d.window:id))))))

(defn paste
  "Paste TEXT where the cursor is, then put the clipboard back. Both writes
are marked transient so clipboard histories skip them."
  [text]
  (let [saved (hs.pasteboard.readAllData)]
    (hs.pasteboard.writeAllData {"public.utf8-plain-text" text
                                 "org.nspasteboard.TransientType" ""})
    (hs.eventtap.keyStroke [:cmd] :v)
    (hs.timer.doAfter
     0.5
     (fn []
       (if (next (or saved {}))
           (hs.pasteboard.writeAllData
            (assoc saved "org.nspasteboard.TransientType" ""))
           (hs.pasteboard.clearContents))))))

(def last-dictation (atom nil))

(defn ax
  "F's result, or nil if the Accessibility call fails, as many apps' do."
  [f]
  (let [(ok result) (pcall f)]
    (when ok result)))

(defn focused-element []
  (ax #(: (hs.axuielement.systemWideElement) :attributeValue :AXFocusedUIElement)))

(defn text-at [element location len]
  (when (and element location (>= location 0))
    (let [s (ax #(element:parameterizedAttributeValue
                  :AXStringForRange {: location :length len}))]
      (when (= (type s) :string) s))))

(defn deliver [d text]
  (if (same-place? d)
      (let [element (focused-element)
            selection (and element (ax #(element:attributeValue :AXSelectedTextRange)))
            at (and (= (type selection) :table) selection.location)
            before (and at (> at 0) (text-at element (- at 1) 1))
            inserted (if (vt.needs-space? before text) (.. " " text) text)]
        (paste inserted)
        ;; Where it went, so `correct-dictation' can fix it in place.
        (reset! last-dictation
                {: text :language d.language :app d.app : element
                 :location (and at (+ at (- (length inserted) (length text))))})
        (say (.. "Voice: " text "   (⌘SPC v c to fix a word)")))
      ;; Never paste into somewhere the user didn't start dictating.
      (do (hs.pasteboard.setContents text)
          (say (.. "Voice: focus moved, so copied instead: " text)))))

(defn prompt
  "Whisper's prompt for LANG, from the configured vocabulary."
  [lang]
  (vt.prompt (?. (config) :vocabulary lang) lang))

(defn words
  "TEXT's words from macOS's on-device tokenizer, which knows Japanese, or nil."
  [text]
  (let [(ok result)
        (hs.osascript.javascript
         (.. "ObjC.import('NaturalLanguage');
const s = $(" (hs.json.encode [text]) "[0]);
const t = $.NLTokenizer.alloc.initWithUnit($.NLTokenUnitWord);
t.string = s;
const ranges = t.tokensForRange($.NSMakeRange(0, s.length));
const out = [];
for (let i = 0; i < ranges.count; i++) {
  out.push(s.substringWithRange(ranges.objectAtIndex(i).rangeValue).js);
}
out;"))]
    (when (and ok (= (type result) :table)) result)))

(defn candidates
  "Words of TEXT that might have been misheard, one per line."
  [text]
  (table.concat (vt.word-candidates text (words text)) "\n"))

(defn transcribe-file
  "Transcribe the WAV at PATH as LANG with the local server, then delete it and
call CALLBACK with the corrected text, or nil and what went wrong. Returns the
curl task, or nil if it couldn't start."
  [path lang callback]
  (let [cfg (config)
        words (?. cfg :vocabulary lang)
        task (curl-task
              
              (fn [code stdout stderr]
                (os.remove path)
                (let [(ok json) (pcall hs.json.decode (or stdout ""))
                      text (and ok (= code 0) (= (type json) :table)
                                (= (type json.text) :string)
                                (vt.clean json.text))]
                  (if text
                      (callback (correct text lang))
                      (callback nil (or (stderr:match "[^\n]+")
                                        (stdout:match "[^\n]+")
                                        (.. "curl exited " code))))))
              ["--silent" "--show-error" "--fail-with-body"
               ;; Local only: never route through a proxy.
               "--noproxy" "*" "--max-time" "300"
               "-F" (.. "file=@" path)
               "--form-string" (.. "language=" lang)
               "--form-string" (.. "prompt=" (vt.prompt words lang))
               "-F" "response_format=json"
               cfg.endpoint])]
    (if (task:start)
        task
        (do (os.remove path) nil))))

(defn markers
  "TEXT's spoken dictation markers carried out (\"new line\", \"question
mark\", \"stop dictation\", \"scratch that\"), as JSON {text, stopped,
scratch} so that leading and trailing newlines survive the trip to Emacs;
scratch: take back the previous dictation."
  [text]
  (let [(text stopped scratch) (vt.markers (or text ""))]
    (hs.json.encode {: text : stopped : scratch})))

(defn take-back
  "Delete the last dictation where it was pasted, for a \"scratch that\" said
on its own, if it's still there and that app is in front. Whether it was."
  []
  (let [{: element : location : text : app} (or (deref last-dictation) {})
        front (hs.application.frontmostApplication)
        len (and text (vt.utf16-length text))]
    (when (and len front app (= (front:pid) (app:pid))
               (= (text-at element location len) text)
               (ax #(element:setAttributeValue :AXSelectedTextRange
                                               {: location :length len})))
      (hs.eventtap.keyStroke [] :delete 0)
      (reset! last-dictation nil)
      true)))

(defn transcribe [d path]
  (set d.phase :transcribing)
  (set d.task
       (transcribe-file path d.language
                        (fn [text err]
                          (when (= (deref dictation) d)
                            (finish)
                            (if (not text) (say (.. "Voice: transcription failed: " err))
                                (= text "") (say "Voice: heard nothing")
                                (let [(text _ scratch-previous) (vt.markers text)
                                      took-back (and scratch-previous (take-back))]
                                  (if (not= text "") (deliver d text)
                                      took-back (say "Voice: took back the last dictation")
                                      scratch-previous
                                      (say "Voice: couldn't take back the last dictation here")
                                      (say "Voice: nothing left to type"))))))))
  (when (not d.task)
    (finish)
    (say "Voice: couldn't run curl")))

(defn cancel-dictation
  "Stop the global dictation and throw it away."
  []
  (when-let [d (deref dictation)]
    (if (= d.phase :transcribing)
        (when d.task (d.task:terminate))
        (cancel))
    (finish)
    (say "Voice: cancelled")))

(declare stop-dictation)

(defn start-dictation []
  (let [d {:phase :starting
           :app (hs.application.frontmostApplication)
           :window (hs.window.focusedWindow)
           :language (language)}
        result (start "⌃⌘L to stop  ·  esc to cancel" "esc to cancel"
                      #(when (and (= (deref dictation) d) (= d.phase :listening))
                         (stop-dictation))
                      "live")]
    (if (result:match "^error:")
        (say (.. "Voice: " (result:gsub "^error: " "")))
        (let [deadline (+ (hs.timer.secondsSinceEpoch) 5)]
          (reset! dictation d)
          (when (and (emacs-running?) (not (deref paused-emms)))
            (reset! paused-emms true)
            (emacs-media "(voice--pause-media)"))
          (when (not (deref escape))
            (reset! escape (hs.hotkey.new [] :escape cancel-dictation)))
          (: (deref escape) :enable)
          (set d.timer
               (hs.timer.doEvery
                0.1
                (fn []
                  (if (not= (deref dictation) d) nil
                      (= (ready?) "yes")
                      (do (d.timer:stop)
                          (set d.phase :listening))
                      (> (hs.timer.secondsSinceEpoch) deadline)
                      (do (cancel)
                          (finish)
                          (say "Voice: no audio from the microphone"))))))))))

(defn stop-dictation []
  (let [d (deref dictation)
        path (stop true)]
    (when d.timer (d.timer:stop))
    (when (deref paused-emms)
      (reset! paused-emms false)
      (emacs-media "(voice--resume-media)"))
    (if (path:match "^error:")
        (do (finish) (say (.. "Voice: " (path:gsub "^error: " ""))))
        (transcribe d path))))

(defn dictate
  "Start dictating into the app in front, or stop and paste the transcript.
In Emacs, voice-dictate does it instead, inserting at point."
  []
  (let [front (hs.application.frontmostApplication)
        d (deref dictation)]
    (cond
      (not (enabled?)) (say "Voice isn't set up on this machine")
      (and (not d) front (= (front:bundleID) "org.gnu.Emacs"))
      ((. (require :emacs) :run-command) :voice-dictate)
      (= (?. d :phase) :transcribing) (say "Voice: still transcribing the last one")
      d (stop-dictation)
      :else (start-dictation))))

(defn choose-language
  "Pick the language to transcribe as, for Emacs too."
  []
  (when (enabled?)
    (let [chooser (hs.chooser.new
                   (fn [choice]
                     (when choice
                       (set-language choice.text)
                       (say (.. "Voice language: " choice.text)))))]
      (chooser:choices (map (fn [l]
                              {:text l :subText (if (= l (language)) "current" "")})
                            (languages)))
      (chooser:show))))

(defn fix-in-place
  "Replace the last dictation with FIXED where it was pasted, if it's still
there and that app is in front; else copy FIXED. Whether it was replaced."
  [fixed]
  (let [{: element : location : text : app} (deref last-dictation)
        front (hs.application.frontmostApplication)
        len (vt.utf16-length text)]
    (if (and front app (= (front:pid) (app:pid))
             (= (text-at element location len) text)
             (ax #(element:setAttributeValue :AXSelectedTextRange
                                             {: location :length len})))
        (do (paste fixed)
            (swap! last-dictation assoc :text fixed)
            true)
        (do (hs.pasteboard.setContents fixed)
            false))))

(defn correct-as [heard meant]
  (let [{: text :language spoken} (deref last-dictation)
        fixed (vt.replace text heard meant)
        language (remember spoken heard meant)]
    (if (language:match "^error:")
        (say (.. "Voice: " language))
        (= fixed text)
        (say (.. "Voice: " heard " → " meant ", for " language
                 " from now on (not in the last dictation)"))
        (fix-in-place fixed)
        (say (.. "Voice: " heard " → " meant ", for " language " from now on"))
        (say (.. "Voice: " heard " → " meant ", for " language
                 " from now on; couldn't edit it there, so copied the fixed text")))))

(defn correct-dictation
  "Fix a misheard word of the last dictation, there and from now on.
In Emacs, voice-correct does it instead."
  []
  (let [front (hs.application.frontmostApplication)]
    (if (not (enabled?)) (say "Voice isn't set up on this machine")
        (and front (= (front:bundleID) "org.gnu.Emacs"))
        ((. (require :emacs) :run-command) :voice-correct)
        (not (deref last-dictation)) (say "Voice: no dictation to correct")
        (minibuffer.completing-read
         "Heard (wrong): "
         (let [{: text} (deref last-dictation)]
           (map (fn [w] {:text w}) (vt.word-candidates text (words text))))
         {:on-accept
          (fn [candidate input]
            (let [heard (if candidate candidate.text input)]
              (if (= (heard:match "^%s*(.-)%s*$") "")
                  (say "Voice: nothing to correct")
                  (do (minibuffer.completing-read
                       (.. "Meant instead of \"" heard "\": ") []
                       {:on-accept (fn [_ meant]
                                     (if (= meant "")
                                         (say "Voice: give what was meant")
                                         (correct-as heard meant)))})
                      (minibuffer.set-input heard)))))}))))

(defn edit-corrections []
  ((. (require :emacs) :run-command) :voice-edit-corrections))

{: start : stop : cancel :ready ready? :recording recording? :enabled enabled?
 : correct : replace : remember : language :set_language set-language : languages
 :transcribe_file transcribe-file : prompt : candidates : markers
 ;; For Emacs, once the transcript of a recording stopped with keep-hud is in.
 :transcribed #(do (hud.done) "ok")
 :test_input #(do (reset! test-input (if (= $1 "") nil $1)) "ok")
 : hear :cancel-hearing cancel-hearing
 : dictate :cancel-dictation cancel-dictation :choose-language choose-language
 :edit-corrections edit-corrections :correct-dictation correct-dictation}
