;; System media controls, as the keyboard's media keys: they act on the app
;; macOS shows in Now Playing (Music, a browser, mpv, EMMS's mpv, ...).
;; EMMS's own controls are in Emacs' mode keymap (Cmd-Shift-, a m e).

(require-macros :lib.clojure)
(local minibuffer (require :lib.minibuffer))
(local menu-extras (require :lib.menu-extras))

(fn system-key [key]
  (doseq [down? [true false]] (: (hs.eventtap.event.newSystemKeyEvent key down?)
                                 :post)))

(fn play-or-pause []
  "Play or pause what is playing (the play/pause media key)."
  (system-key :PLAY))

(fn next-track []
  "Next track (the next-track media key)."
  (system-key :NEXT))

(fn previous-track []
  "Previous track (the previous-track media key)."
  (system-key :PREVIOUS))

(fn volume-up []
  "Raise the system volume (the volume-up key)."
  (system-key :SOUND_UP))

(fn volume-down []
  "Lower the system volume (the volume-down key)."
  (system-key :SOUND_DOWN))

(fn mute []
  "Mute or unmute the system volume (the mute key)."
  (system-key :MUTE))

(fn now-playing []
  "Show or hide macOS's Now Playing (art, title, controls, position), or
  Control Center when Now Playing isn't in the menu bar."
  (if-let [item
           (or (menu-extras.find :com.apple.menuextra.now-playing)
               (menu-extras.find :com.apple.menuextra.controlcenter))]
          (: item :performAction :AXPress)
          (minibuffer.message "Can't find Now Playing in the menu bar")))

{: play-or-pause
 : next-track
 : previous-track
 : volume-up
 : volume-down
 : mute
 : now-playing}
