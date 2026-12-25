"
Launcher: open apps, files, settings and commands from the minibuffer.

Type to narrow, RET to run the selection. What you type can also be:

  2^10 / 3        a calculation (or =expr with math functions, e.g. =sqrt(2)),
                  RET copies the result
  g foo bar       a web search by keyword, see `web-searches`
  example.com     a URL to open
  'foo  open foo  file search with Spotlight (find foo reveals, in foo searches
                  contents)
  $ cmd           a shell command to run in a terminal

Every other input ends with fallback web searches.

  RET    run            s-RET  reveal in Finder     M-RET M-w  copy
  s-l    Large Type     s-y    Quick Look           s-e  open a file in Emacs
  C-.    choose an action for the selection

The items you pick most often move to the top.
"
(require-macros :lib.clojure)
(ns launcher
  (:require [lib.minibuffer :as minibuffer]
            [lib.large-type :as large-type]
            [system-shortcuts]
            [lib.core :refer [map filter keep mapcat find-first every? take
                              sort-by count empty? string? conj conj! assoc!
                              update fnil inc atom deref reset! swap! assoc
                              dissoc]]
            [lib.string :as str]))

(def home (os.getenv :HOME))

(def app-dirs ["/Applications"
                 "/System/Applications"
                 "/System/Library/CoreServices/Applications"
                 (.. home "/Applications")])

(def extra-apps ["/System/Library/CoreServices/Finder.app"])

(def web-searches
       [{:keyword :g :name :Google :fallback true
         :url "https://www.google.com/search?q=%s"}
        {:keyword :ddg :name :DuckDuckGo :fallback true
         :url "https://duckduckgo.com/?q=%s"}
        {:keyword :wiki :name :Wikipedia :fallback true
         :url "https://en.wikipedia.org/wiki/Special:Search?search=%s"}
        {:keyword :yt :name :YouTube
         :url "https://www.youtube.com/results?search_query=%s"}
        {:keyword :gh :name :GitHub :url "https://github.com/search?q=%s"}
        {:keyword :maps :name :Maps :url "maps://?q=%s"}
        {:keyword :nix :name "Nix packages"
         :url "https://search.nixos.org/packages?query=%s"}
        {:keyword :amazon :name :Amazon :url "https://www.amazon.com/s?k=%s"}
        {:keyword :imdb :name :IMDb :url "https://www.imdb.com/find?q=%s"}
        {:keyword :translate :name "Google Translate"
         :url "https://translate.google.com/?sl=auto&tl=en&text=%s"}
        {:keyword :define :name :Dictionary :url "dict://%s"}])

(def terminal "/Applications/Ghostty.app")
(def file-limit 200)
(def file-rows 50)
(def usage-key "launcher.usage")


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn open [...]
  (: (hs.task.new "/usr/bin/open" nil [...]) :start))

(defn abbreviate [path]
  (if (str.starts-with? path home)
      (.. "~" (path:sub (+ (length home) 1)))
      path))

(defn dirname [path] (or (path:match "^(.*)/[^/]+/?$") "/"))

(defn basename [path] (or (path:match "([^/]+)/?$") path))

(defn copy [text]
  (hs.pasteboard.setContents text)
  (minibuffer.message (.. "Copied " text)))

(defn confirm [prompt f]
  (fn [] (minibuffer.y-or-n-p prompt f)))

(defn applescript [source]
  (fn []
    (let [(ok _ err) (hs.osascript.applescript source)]
      (when-not ok
        (minibuffer.message (.. "Failed: " (hs.inspect err)))))))

(defn system-key [key]
  (fn []
    (doseq [down? [true false]]
      (: (hs.eventtap.event.newSystemKeyEvent key down?) :post))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sources
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn scan-apps
  "Apps in `app-dirs` and their subfolders, e.g. Utilities and Nix Apps."
  []
  (let [acc []
        seen {}]
    (fn add [path]
      (let [real (or (hs.fs.pathToAbsolute path) path)]
        (when-not (. seen real)
          (assoc! seen real true)
          (conj! acc {:text (: (basename path) :gsub "%.app$" "")
                      :annotation (abbreviate (dirname path))
                      :kind :app
                      : path
                      :id (.. "app:" real)}))))
    (fn scan [dir depth]
      (let [(ok iter state) (pcall hs.fs.dir dir)]
        (when (and ok iter)
          ;; A directory iterator, not a collection.
          (each [name (values iter state)]
            (when-not (name:match "^%.")
              (let [path (.. dir "/" name)]
                (cond (name:match "%.app$") (add path)
                      (and (< depth 2)
                           (= (hs.fs.attributes path :mode) :directory))
                      (scan path (+ depth 1)))))))))
    (doseq [dir app-dirs] (scan dir 0))
    (doseq [path extra-apps] (add path))
    acc))

(def panes-cache (atom nil))

;; Panes whose extension has no usable name, or that should not be listed.
(def pane-names {"com.apple.Battery-Settings.extension" :Battery
                   "com.apple.HeadphoneSettings" :Headphones
                   "com.apple.settings.Storage" :Storage
                   "com.apple.SecurityImprovements-Settings.extension" false
                   "com.apple.FollowUpSettings.FollowUpSettingsExtension" false})

(defn read-panes
  "Each System Settings pane's id and name, false for the ones not listed."
  []
  (let [ext-dir "/System/Library/ExtensionKit/Extensions/"
        panes {"com.apple.systempreferences.GeneralSettings" :General}]
    (each [name (hs.fs.dir ext-dir)]
      (when (name:match "%.appex$")
        (let [contents (.. ext-dir name "/Contents/")
              info (or (hs.plist.read (.. contents "Info.plist")) {})
              id info.CFBundleIdentifier
              point (?. info :EXAppExtensionAttributes :EXExtensionPointIdentifier)]
          (when (and id (= point "com.apple.Settings.extension.ui"))
            (let [loc (hs.plist.read (.. contents "Resources/InfoPlist.loctable"))
                  en (or (?. loc :en) {})
                  override (. pane-names id)]
              (assoc! panes id (if (not= override nil) override
                                   (or en.CFBundleDisplayName en.CFBundleName
                                       info.CFBundleDisplayName))))))))
    panes))

(defn pane-candidate [[id name]]
  (when name
    {:text name
     :annotation "System Settings"
     :keywords "settings preferences"
     :kind :url
     :url (.. "x-apple.systempreferences:" id)
     :id (.. "pane:" id)}))

(defn settings-panes
  "The panes of System Settings, including General's."
  []
  (when-not (deref panes-cache)
    (reset! panes-cache (->> (read-panes)
                             (keep pane-candidate)
                             (sort-by #(. $1 :text)))))
  (deref panes-cache))

(defn command [text f keywords]
  {: text :annotation :System :kind :command :run f : keywords
   :id (.. "command:" text)})

(defn via
  "Call F of MODULE, required only when it runs."
  [module f]
  #((. (require module) f)))

(defn system-commands []
  [(command "Lock Screen" hs.caffeinate.lockScreen)
   (command "Sleep" hs.caffeinate.systemSleep)
   (command "Sleep Displays" #(hs.execute "pmset displaysleepnow"))
   (command "Start Screen Saver" hs.caffeinate.startScreensaver)
   (command "Restart…" (confirm "Restart?" hs.caffeinate.restartSystem) "reboot")
   (command "Shut Down…" (confirm "Shut down?" hs.caffeinate.shutdownSystem)
            "shutdown power off")
   (command "Log Out…" (confirm "Log out?" hs.caffeinate.logOut) "logout sign")
   (command "Open Trash" #(open (.. home "/.Trash")))
   (command "Empty Trash…"
            (confirm "Empty the Trash?"
                     (applescript "tell application \"Finder\" to empty trash")))
   (command "Eject All Disks"
            (applescript "tell application \"Finder\" to eject (every disk whose ejectable is true)")
            "unmount")
   (command "Toggle Dark Mode"
            (applescript "tell application \"System Events\" to tell appearance preferences to set dark mode to not dark mode")
            "appearance light")
   (command "Keep Awake"
            #(minibuffer.message
              (if (hs.caffeinate.toggle :displayIdle)
                  "Keeping the Mac awake"
                  "The Mac may sleep again"))
            "caffeinate prevent sleep")
   (command "Play/Pause" #((. (require :media) :play-or-pause)) "music media")
   (command "Next Track" #((. (require :media) :next-track)) "music media")
   (command "Previous Track" #((. (require :media) :previous-track)) "music media")
   (command "Now Playing" #((. (require :media) :now-playing)) "music media song album art")
   (command "Open mpv" #((. (require :mpv) :open)) "mpv video player music media")
   (command "Convert Time" #((. (require :timeconvert) :convert))
            "time zone tz date calendar world clock")
   (command "Mute" (system-key :MUTE) "volume sound")
   (command "Volume Up" (system-key :SOUND_UP) "sound")
   (command "Volume Down" (system-key :SOUND_DOWN) "sound")
   (command "Clipboard History" #((. (require :clipboard) :show)) "paste")
   (command (if ((. (require :clipboard) :paused?))
                "Resume Clipboard History"
                "Pause Clipboard History")
            #((. (require :clipboard) :toggle-pause))
            "clipboard record incognito private")
   (command "Clear Clipboard History…"
            (confirm "Clear the clipboard history?"
                     #((. (require :clipboard) :clear))))
   (command "Reload Hammerspoon" #((. (require :quit) :reload)) "config restart")
   (command "Relaunch Hammerspoon" #((. (require :quit) :relaunch)) "restart")
   (command "Quit Hammerspoon…" #((. (require :quit) :quit)) "exit")
   (command "Hammerspoon Console" hs.toggleConsole "log repl")
   (command "Clear Hammerspoon Console" #((. (require :quit) :clear-console)) "log")
   (command "Switch App" (via :buffers :switch-to-app) "buffer")
   (command "Switch Window" (via :buffers :switch-to-window) "buffer")
   (command "List Apps" (via :buffers :list-apps) "ibuffer buffers")
   (command "Last App" (via :buffers :last-app) "buffer previous")
   (command "Hide App" (via :buffers :bury-app) "bury buffer")
   (command "New Window" (via :buffers :new-window) "clone buffer")
   (command "Find File" (via :files :find-file) "open spotlight")
   (command "Recent Files" (via :files :recent-files) "recentf open")
   (command "Reveal File in Finder" (via :files :reveal) "dired jump")
   (command "Copy File Path" (via :files :copy-path) "yank name")
   (command "Copy File…" (via :files :duplicate) "duplicate")
   (command "Rename File…" (via :files :rename) "move")
   (command "Move File to Trash…" (via :files :trash) "delete")
   (command "Visit Hammerspoon Config" (via :files :visit-config) "emacs init edit")
   (command "Set Bookmark" (via :bookmarks :bookmark-set) "mark")
   (command "Jump to Bookmark" (via :bookmarks :bookmark-jump) "mark")
   (command "Delete Bookmark" (via :bookmarks :bookmark-delete) "mark")
   (command "Search Menu Items" (via :hints :menu-search) "menu bar imenu")
   (command "Link Hints" (via :hints :show-link-hints) "ace link avy")
   (command "Repeat Minibuffer" (via :lib.minibuffer :repeat) "resume vertico")
   (command "Shell Command" (via :shell :shell-command) "run terminal")
   (command "Select Window" (via :ace-window :select-window) "ace avy")
   (command "Delete Window" (via :ace-window :delete-window) "ace close")
   (command "Swap Window" (via :ace-window :swap-window) "ace")
   (command "Start Keyboard Macro" (via :kmacro :start) "kmacro record")
   (command "Stop Keyboard Macro" (via :kmacro :stop) "kmacro record")
   (command "Call Keyboard Macro" (via :kmacro :call-last) "kmacro replay")
   (command "Name Keyboard Macro" (via :kmacro :name-last) "kmacro save")
   (command "Run Keyboard Macro" (via :kmacro :run-named) "kmacro replay")
   (command "Delete Keyboard Macro" (via :kmacro :delete-named) "kmacro")
   (command "Clear Keyboard Macros…" (via :kmacro :confirm-clear) "kmacro forget")
   (command "Clear Shell Command History…" (via :shell :confirm-clear) "forget")
   (command "Clear Eval History…" (via :eval :confirm-clear) "fennel forget")
   (command "Clear History…" (via :privacy :clear-history)
            "forget privacy security recent macros shell launcher")
   (command "Clear All History…" (via :privacy :confirm-clear-all)
            "forget everything privacy security")])

(defn volume-commands []
  (keep (fn [[path info]]
          (when (or info.NSURLVolumeIsEjectableKey info.NSURLVolumeIsRemovableKey)
            (command (.. "Eject " (or info.NSURLVolumeLocalizedNameKey
                                      (basename path)))
                     #(let [(ok err) (hs.fs.volume.eject path)]
                        (minibuffer.message
                         (if ok (.. "Ejected " path)
                             (.. "Could not eject " path ": "
                                 (tostring err)))))
                     "unmount")))
        (or (hs.fs.volume.allVolumes) {})))

(defn app-commands [app]
  (let [name (or (: app :name) "?")]
    (map (fn [[verb f]]
           {:text (.. verb " " name)
            :annotation "Running"
            :kind :command
            :run f
            :id (.. "running:" verb ":" name)})
         [[:Quit #(: app :kill)]
          [:Hide #(: app :hide)]
          ["Force Quit" #(: app :kill9)]
          [:Relaunch #((. (require :buffers) :relaunch) app)]])))

(defn running-app-commands []
  (->> (hs.application.runningApplications)
       (filter #(= (: $1 :kind) 1))
       (mapcat app-commands)))

(defn shortcut-commands []
  (let [(ok cmds) (pcall system-shortcuts.commands)]
    (map (fn [c]
           {:text c.name
            :annotation c.category
            :kind :command
            :run #(system-shortcuts.run c.id)
            :id (.. "shortcut:" c.id)})
         (if ok cmds []))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Usage
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn usage [] (or (hs.settings.get usage-key) {}))

(defn record-use [candidate]
  (when candidate.id
    (hs.settings.set usage-key
                     (update (usage) candidate.id (fnil inc 0)))))

(defn history-count [] (count (usage)))

(defn clear-history
  "Forget how often each item was picked, so none is ranked first."
  []
  (hs.settings.clear usage-key))

(defn by-usage
  "CANDIDATES, most used first, otherwise in their original order."
  [candidates]
  (let [counts (usage)]
    (sort-by #(- (or (. counts (or $1.id "")) 0)) candidates)))

;; The apps found by the last scan, dropped when an app folder changes.
(def apps-cache (atom nil))

(defn cached-apps []
  (when-not (deref apps-cache) (reset! apps-cache (scan-apps)))
  (deref apps-cache))

(defn source-items
  "The candidates of SOURCE, none if it fails."
  [source]
  (let [(ok items) (pcall source)]
    (if ok
        items
        (do (print (.. "launcher: " (tostring items)))
            []))))

(defn collection []
  (->> [cached-apps settings-panes system-commands volume-commands
        shortcut-commands running-app-commands]
       (mapcat source-items)
       (by-usage)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Candidates computed from the input
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def calc-env (setmetatable {:e (math.exp 1) :ln math.log}
                            {:__index math}))

(defn calculate
  "The value of INPUT as arithmetic, or as any math expression after =."
  [input]
  (let [explicit (input:match "^=%s*(.+)$")
        expr (or explicit input)]
    (when (and (or explicit
                   (and (expr:match "%d") (expr:match "[%+%-%*/%%%^]")))
               (not (expr:match "[^%w%s%.%+%-%*/%%%^%(%),_]"))
               (every? (fn [id]
                         (or (= (type (. calc-env id)) :number)
                             (= (type (. calc-env id)) :function)))
                       (str.re-seq "%a[%w_]*" expr)))
      (let [f (load (.. "return " expr) :calc :t calc-env)
            (ok value) (when f (pcall f))]
        (when (and ok (= (type value) :number) (= value value))
          (cond (and (= (math.type value) :float)
                     (= value (math.floor value))
                     (< (math.abs value) 1e15))
                (string.format "%d" value)
                (= (math.type value) :integer) (tostring value)
                :else (string.format "%.12g" value)))))))

(defn url-of [input]
  (cond (input:match "^%a[%w+.-]*://%S+$") input
        (let [host (or (input:match "^([%w.-]+)$") (input:match "^([%w.-]+)[:/]%S*$"))]
          (and host (host:match "^[%w-]+%.[%w.-]*%a%a$")))
        (.. "https://" input)))

(defn search-candidate [search query]
  (let [encoded (: (hs.http.encodeForQuery query) :gsub "%%" "%%%%")
        url (search.url:gsub "%%s" encoded)]
    {:text (.. "Search " search.name " for " query)
     :annotation search.keyword
     :kind :url
     : url}))

;; Spotlight file search, run in the background as the input changes.
(def files (atom {:query nil :results [] :done false :task nil :timer nil}))

(defn file-query [terms content?]
  (if content?
      terms
      (str.join " && "
                (map (fn [term]
                       (.. "kMDItemFSName == \"*" (term:gsub "[\"\\*]" "\\%0") "*\"cd"))
                     (str.re-seq "%S+" terms)))))

(defn file-rank
  "Lower is better: files in the home folder first, then shorter paths."
  [path]
  (+ (if (str.starts-with? path (.. home "/")) 0 1000)
     (if (path:match "/Library/") 500 0)
     (length path)))

(defn file-candidate [path]
  {:text (basename path) :annotation (abbreviate (dirname path)) :kind :file
   : path})

(defn finish-file-search [key paths]
  (when (= (. (deref files) :query) key)
    (swap! files assoc
           :results (->> paths
                         (sort-by file-rank)
                         (take file-rows)
                         (map file-candidate))
           :done true)
    (swap! files dissoc :task)
    (minibuffer.refresh)))

(defn start-file-search [key query content?]
  (let [paths []
        seen {}
        unfinished (atom "")]
    (fn add-lines [data]
      (let [text (.. (deref unfinished) (or data ""))]
        (reset! unfinished (or (text:match "[^\n]*$") ""))
        (doseq [line (str.re-seq "([^\n]*)\n" text)]
          (when (and (not= line "") (not (. seen line)) (not (line:match "/%."))
                     (< (length paths) file-limit))
            (assoc! seen line true)
            (conj! paths line)))))
    (swap! files assoc :task
           (hs.task.new "/usr/bin/mdfind"
                        (fn [_ stdout]
                          (add-lines stdout)
                          (finish-file-search key paths))
                        (fn [task stdout]
                          (add-lines stdout)
                          (when (>= (length paths) file-limit)
                            (: task :terminate))
                          true)
                        [(file-query query content?)]))
    (: (. (deref files) :task) :start)))

(defn file-search
  "The file search results for QUERY so far, starting the search if needed."
  [query content?]
  (let [key (.. (if content? "in:" "name:") query)]
    (when (not= (. (deref files) :query) key)
      (let [{: task : timer} (deref files)]
        (when task
          (: task :terminate)
          (swap! files dissoc :task))
        (when timer (: timer :stop)))
      (swap! files assoc :query key :results [] :done false)
      (swap! files assoc :timer
             (hs.timer.doAfter 0.15 #(when (= (. (deref files) :query) key)
                                       (start-file-search key query content?)))))
    (let [{: done : results} (deref files)]
      (cond (and done (empty? results))
            [{:text (.. "No files match " query) :kind :none}]
            (not done) (conj results {:text "Searching…" :kind :none})
            :else results))))

(defn shell-candidate [cmd]
  (if (= cmd "")
      {:text "Type a shell command to run in a terminal" :kind :none}
      {:text (.. "Run " cmd) :annotation "Terminal" :kind :shell :command cmd}))

(defn file-candidates [q mode]
  (if (= q "")
      [{:text "Type a file name" :kind :none}]
      (map (fn [c]
             (if (and (= c.kind :file) (= mode :find))
                 {:text c.text :annotation c.annotation :kind :reveal
                  :path c.path}
                 c))
           (file-search q (= mode :in)))))

(defn dynamic [input]
  (let [input (str.trim input)
        (keyword query) (input:match "^(%S+)%s+(.+)$")
        search (when keyword
                 (find-first #(= $1.keyword keyword) web-searches))
        file-mode (cond (input:match "^'") [(str.trim (input:sub 2)) :open]
                        (= keyword :open) [query :open]
                        (= keyword :find) [query :find]
                        (= keyword :in) [query :in])]
    (cond
      (= input "") {}
      (input:match "^%$") {:only [(shell-candidate (str.trim (input:sub 2)))]}
      file-mode (let [[q mode] file-mode]
                  {:only (file-candidates q mode)})
      :else
      (let [result (calculate input)
            url (url-of input)
            before (cond-> []
                     result (conj {:text (.. "= " result) :annotation "Copy"
                                   :kind :copy :value result})
                     search (conj (search-candidate search query))
                     url (conj {:text (.. "Open " url) :annotation "URL"
                                :kind :url : url}))]
        {: before
         :after (if search []
                    (->> web-searches
                         (filter #(. $1 :fallback))
                         (map #(search-candidate $1 input))))}))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Actions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn run-in-terminal [cmd]
  (let [shell (or (os.getenv :SHELL) "/bin/zsh")
        script (.. cmd "; exec " shell " -l")]
    (if (hs.fs.attributes terminal)
        (open "-na" terminal "--args" "-e" shell "-lc" script)
        (hs.osascript.applescript
         (.. "tell application \"Terminal\"\nactivate\ndo script "
             (hs.inspect script) "\nend tell")))))

(defn value-of
  "What copying or Large Type use for CANDIDATE."
  [candidate]
  (or candidate.value candidate.path candidate.url candidate.command
      candidate.text))

(defn run [candidate]
  (case candidate.kind
    :app (open candidate.path)
    :file (open candidate.path)
    :reveal (open "-R" candidate.path)
    :url (open candidate.url)
    :command (candidate.run)
    :copy (copy candidate.value)
    :shell (run-in-terminal candidate.command)))

(defn accept [candidate input flags]
  (when (and candidate (not= candidate.kind :none))
    (record-use candidate)
    (cond (and flags flags.cmd candidate.path) (open "-R" candidate.path)
          (and flags flags.alt) (copy (value-of candidate))
          :else (run candidate))))

(defn quick-look [candidate]
  (when (and candidate candidate.path)
    (let [task (hs.task.new "/usr/bin/qlmanage" nil ["-p" candidate.path])]
      (: task :start)
      ;; The preview opens in the background; bring it forward so ESC or
      ;; Space close it.
      (hs.timer.doAfter 0.5
                        #(when-let [app (hs.application.applicationForPID (: task :pid))]
                           (: app :activate true))))))

(defn file? [candidate]
  (and candidate candidate.path (or (= candidate.kind :file) (= candidate.kind :reveal))))

(defn open-in-emacs [candidate]
  (if (file? candidate)
      (do
        ((. (require :emacs) :emacsclient) ["-n" candidate.path])
        (hs.timer.doAfter 0.2 #(hs.application.launchOrFocus :Emacs)))
      (minibuffer.message "Only files open in Emacs")))

(defn large-type-of [candidate input]
  (large-type.show (if (and candidate (not= candidate.kind :none)) (value-of candidate) input)))

(defn action-item [text key f]
  {: text :annotation key :run f})

(defn act
  "Choose what to do with CANDIDATE from a list of the actions that apply to it."
  [candidate input]
  (when (and candidate (not= candidate.kind :none))
    (let [c candidate
          path c.path
          file (file? c)
          items (cond-> [(if file
                             (action-item "Open" "RET" #(open path))
                             (action-item "Run" "RET" #(run c)))]
                  file (conj (action-item "Open in Emacs" "s-e" #(open-in-emacs c)))
                  path (conj (action-item "Reveal in Finder" "s-RET" #(open "-R" path)))
                  true (conj (action-item (if path "Copy Path" "Copy") "M-w"
                                          #(copy (value-of c))))
                  file (conj (action-item "Copy Name" nil #(copy c.text)))
                  path (conj (action-item "Quick Look" "s-y" #(quick-look c)))
                  true (conj (action-item "Large Type" "s-l"
                                          #(large-type-of c input))))]
      (minibuffer.completing-read
       (.. c.text ": ")
       items
       {:on-accept (fn [choice]
                     (when choice
                       (record-use c)
                       (choice.run)))}))))

(def actions
     {"M-w" #(when $1 (copy (value-of $1)))
      "s-l" large-type-of
      "s-y" quick-look
      "s-e" open-in-emacs
      "C-." act})

(def warm-timer (atom nil))
(def apps-watchers (atom nil))

(defn show
  "Open the launcher in the minibuffer, with ?INPUT typed in, e.g. ' to start
  a file search."
  [?input]
  (minibuffer.completing-read "Run: " (collection)
                              {:on-accept accept
                               : dynamic
                               : actions})
  (when (string? ?input) (minibuffer.set-input ?input)))

(defn read-file
  "Read one of PATHS in the minibuffer and open it, with the launcher's file
  keys (s-RET reveals, M-w copies the path, s-y, s-e, C-.)."
  [prompt paths]
  (minibuffer.completing-read prompt (map file-candidate paths)
                              {:on-accept accept : actions}))

(defn watch-apps
  "A watcher on DIR, when it exists, that drops the cached apps."
  [dir]
  (when (hs.fs.attributes dir)
    (: (hs.pathwatcher.new dir #(reset! apps-cache nil)) :start)))

(defn init
  "Read the apps, Settings panes and shortcuts ahead of the first show, which
  would otherwise take a few hundred milliseconds to open, and watch the app
  folders so installed or removed apps are scanned again."
  []
  (reset! warm-timer (hs.timer.doAfter 1 #(collection)))
  (reset! apps-watchers (keep watch-apps app-dirs))
  (deref apps-watchers))

{: init
 : show
 : read-file
 : open
 : abbreviate
 : system-commands
 : history-count
 : clear-history
 : collection
 : calculate
 : url-of
 : web-searches
 : dynamic}
