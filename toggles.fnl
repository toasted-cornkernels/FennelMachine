"Toggle system settings, like Spacemacs' SPC T: appearance, Dock and menu
bar hiding, hidden files, Do Not Disturb, keeping awake, mute, Wi-Fi and
Bluetooth. Each echoes the new state; turning a connection off asks first."

(require-macros :lib.clojure)
(local {: find-first} (require :lib.core))
(local minibuffer (require :lib.minibuffer))
(local menu-extras (require :lib.menu-extras))
(local system-shortcuts (require :system-shortcuts))
(local holders (require :lib.holders))

(local blueutil (find-first #(hs.fs.attributes $1)
                            [(.. :/etc/profiles/per-user/ (os.getenv :USER)
                                 :/bin/blueutil)
                             :/run/current-system/sw/bin/blueutil
                             :/opt/homebrew/bin/blueutil
                             :/usr/local/bin/blueutil]))

(local bluetooth-settings
       "x-apple.systempreferences:com.apple.preference.security?Privacy_Bluetooth")

;; "Turn Do Not Disturb On/Off" in Keyboard Shortcuts › Mission Control.
(local do-not-disturb-hotkey 175)
;; Set while Do Not Disturb is on because a holder turned it on; kept across
;; reloads.
(local do-not-disturb-owned :do-not-disturb.owned)
(local do-not-disturb-linger 30)
;; The same for keeping the display awake.
(local keep-awake-owned :keep-awake.owned)
(local keep-awake-linger 10)

(fn on-off [on?] (if on? :on :off))

(fn system-events [script]
  "Run SCRIPT in System Events and return its result, or nil on failure."
  (let [(ok result) (hs.osascript.applescript (.. "tell application \"System Events\"
" script "\nend tell"))]
    (when ok result)))

(fn sh [command]
  "Run COMMAND in a shell: its output and whether it succeeded."
  (let [(output ok) (hs.execute command)]
    (values (or output "") ok)))

;; Toggles ==========================================
;; ==================================================

(fn toggle-dark-mode []
  (let [dark? (system-events "tell appearance preferences
                  set dark mode to not dark mode
                  return dark mode
                end tell")]
    (minibuffer.message (.. "Dark mode " (on-off dark?)))))

(fn toggle-dock-preference [property label]
  "Flip the Dock preference PROPERTY (e.g. autohide) in a separate osascript.
  Run inside Hammerspoon, apps (Hammerspoon itself, sometimes Emacs) can be
  left with the screen's usable area from before the change, so that windows
  stop short of the space the menu bar freed."
  (: (hs.task.new :/usr/bin/osascript
                  (fn [_ out]
                    (minibuffer.message (.. label " "
                                            (on-off (= (out:match "%S+") :true)))))
                  [:-e
                   (.. "tell application \"System Events\" to tell dock preferences
                               set " property " to not "
                       property "\n                               return "
                       property "\n                             end tell")])
     :start))

(fn toggle-dock-autohide []
  (toggle-dock-preference :autohide "Dock hiding"))

(fn toggle-menu-bar-autohide []
  (toggle-dock-preference "autohide menu bar" "Menu bar hiding"))

(fn toggle-hidden-files []
  "Show or hide dotfiles in Finder, which has to relaunch to notice."
  (let [(current) (sh "defaults read com.apple.finder AppleShowAllFiles 2>/dev/null")
        show? (not (current:match "^%s*[1Yy]"))]
    (minibuffer.y-or-n-p (.. (if show? :Show :Hide)
                             " hidden files? Finder relaunches.")
                         (fn []
                           (sh (.. "defaults write com.apple.finder AppleShowAllFiles -bool "
                                   (tostring show?)))
                           (sh "/usr/bin/killall Finder")
                           (minibuffer.message (.. "Hidden files "
                                                   (if show? :shown :hidden)))))))

(fn do-not-disturb? []
  "Whether a Focus such as Do Not Disturb is on, going by its menu extra, which
  macOS shows while one is active (the Focus database itself needs Full Disk
  Access); nil if the menu bar can't be read."
  (when (menu-extras.readable?)
    (not= nil (menu-extras.find :com.apple.menuextra.focusmode))))

(fn toggle-do-not-disturb []
  (let [was-on? (do-not-disturb?)]
    ;; Turned by hand, it's no longer a holder's to turn back.
    (hs.settings.set do-not-disturb-owned nil)
    (system-shortcuts.run do-not-disturb-hotkey)
    (minibuffer.message (if (= was-on? nil)
                            "Do Not Disturb toggled"
                            (.. "Do Not Disturb " (on-off (not was-on?)))))))

(fn start-holding-do-not-disturb [holder]
  (case (do-not-disturb?)
    false (do
            (hs.settings.set do-not-disturb-owned true)
            (system-shortcuts.run do-not-disturb-hotkey)
            (minibuffer.message (.. "Do Not Disturb on for the " holder)))
    nil
    (minibuffer.message "Can't tell whether Do Not Disturb is on: the menu bar can't be read")))

(fn stop-holding-do-not-disturb []
  "Turn Do Not Disturb back off, if a holder turned it on and it is still on."
  (when (hs.settings.get do-not-disturb-owned)
    (hs.settings.set do-not-disturb-owned nil)
    (when (do-not-disturb?)
      (system-shortcuts.run do-not-disturb-hotkey)
      (minibuffer.message "Do Not Disturb off"))))

(local do-not-disturb-holders
       (holders.new {:acquire start-holding-do-not-disturb
                     :release stop-holding-do-not-disturb
                     :linger do-not-disturb-linger}))

(fn hold-do-not-disturb [holder]
  "Keep Do Not Disturb on on behalf of HOLDER, e.g. :call, turning it on if
  it's off. Once no holder remains for a grace period, it goes back off, unless
  it was on already or was turned by hand meanwhile."
  (do-not-disturb-holders.hold holder))

(fn release-do-not-disturb [holder]
  "Drop HOLDER's claim on Do Not Disturb."
  (do-not-disturb-holders.release holder))

(fn toggle-keep-awake []
  ;; Turned by hand, it's no longer a holder's to turn back.
  (hs.settings.set keep-awake-owned nil)
  (minibuffer.message (if (hs.caffeinate.toggle :displayIdle)
                          "Keeping the Mac awake"
                          "The Mac may sleep again")))

(fn start-keeping-awake [holder]
  (when (not (hs.caffeinate.get :displayIdle))
    (hs.settings.set keep-awake-owned true)
    (hs.caffeinate.set :displayIdle true)
    (minibuffer.message (.. "Keeping the display awake for the " holder))))

(fn stop-keeping-awake []
  "Let the display sleep again, if a holder kept it awake and it still is."
  (when (hs.settings.get keep-awake-owned)
    (hs.settings.set keep-awake-owned nil)
    (when (hs.caffeinate.get :displayIdle)
      (hs.caffeinate.set :displayIdle false)
      (minibuffer.message "The display may sleep again"))))

(local keep-awake-holders
       (holders.new {:acquire start-keeping-awake
                     :release stop-keeping-awake
                     :linger keep-awake-linger}))

(fn hold-keep-awake [holder]
  "Keep the display awake on behalf of HOLDER, e.g. :slideshow. Once no holder
  remains for a grace period, it may sleep again, unless it was kept awake
  already or keeping it awake was toggled by hand meanwhile."
  (keep-awake-holders.hold holder))

(fn release-keep-awake [holder]
  "Drop HOLDER's claim on keeping the display awake."
  (keep-awake-holders.release holder))

(fn toggle-mute []
  (if-let [device (hs.audiodevice.defaultOutputDevice)]
          (let [muted? (not (device:muted))]
            (device:setMuted muted?)
            (minibuffer.message (.. (device:name)
                                    (if muted? " muted" " unmuted"))))
          (minibuffer.message "No output device")))

(fn wifi-device []
  (let [(ports) (sh "/usr/sbin/networksetup -listallhardwareports")]
    (ports:match "Hardware Port: Wi%-Fi\nDevice: (%S+)")))

(fn toggle-wifi []
  (if-let [device (wifi-device)]
          (let [(power) (sh (.. "/usr/sbin/networksetup -getairportpower "
                                device))
                on? (power:match ": On")
                set-power (fn [state]
                            (sh (.. "/usr/sbin/networksetup -setairportpower "
                                    device " " state))
                            (minibuffer.message (.. "Wi-Fi " state)))]
            (if on?
                (minibuffer.y-or-n-p "Turn Wi-Fi off?" #(set-power :off))
                (set-power :on)))
          (minibuffer.message "No Wi-Fi device")))

(fn toggle-bluetooth []
  (let [(power ok) (if blueutil (sh (.. blueutil " -p 2>&1")) (values "" false))
        set-power (fn [state]
                    (sh (.. blueutil " -p " state))
                    (minibuffer.message (.. "Bluetooth " state)))]
    (if (not blueutil) (minibuffer.message "blueutil is not installed")
        (not ok) (do
                  (minibuffer.message "Hammerspoon needs Bluetooth access: Privacy & Security › Bluetooth")
                  (hs.urlevent.openURL bluetooth-settings))
        (power:match "^%s*1")
        (minibuffer.y-or-n-p "Turn Bluetooth off? Bluetooth keyboards and mice disconnect."
                             #(set-power :off)) (set-power :on))))

{: do-not-disturb?
 : hold-do-not-disturb
 : release-do-not-disturb
 : hold-keep-awake
 : release-keep-awake
 : toggle-dark-mode
 : toggle-dock-autohide
 : toggle-menu-bar-autohide
 : toggle-hidden-files
 : toggle-do-not-disturb
 : toggle-keep-awake
 : toggle-mute
 : toggle-wifi
 : toggle-bluetooth}
