"
Colour themes for the which-key panel, minibuffer, help viewer, hints and HUDs,
after the Emacs themes of the same names. `palette` is shared and updated in
place, so whatever draws next reads the current theme's colours.

Colours are written as Emacs shows them (sRGB), but Hammerspoon reads hex
colours as Generic RGB, which renders them lighter; `palette` holds them
converted, so they show on screen as they do in Emacs.

Besides the themes, two choices follow something else:
  emacs  (the default) follows Emacs: spacehammer.el's
         `spacehammer-theme-sync-mode`, which Hammerspoon turns on whenever it
         finds Emacs' server, pushes every theme change through `from-emacs`.
         A theme defined here is shown as such; any other is derived from the
         colours of Emacs' faces. Without Emacs, the last one it pushed.
  auto   follows the macOS appearance, like Emacs' auto-dark: dark picks
         `auto-themes.dark`, light picks `auto-themes.light`.
"

(require-macros :lib.clojure)
(local {: atom : deref : reset! : map : keys : merge : sort}
       (require :lib.core))

(local str (require :lib.string))

(local setting :theme)
(local emacs-setting :theme.emacs)
(local default :emacs)
(local fallback :batppuccin-mocha)
(local auto-themes {:dark :tron-legacy :light :batppuccin-latte})

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Colours
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn hex->rgb [hex]
  (let [h (hex:gsub "^#" "")
        h (if (= (length h) 3) (h:gsub "." "%0%0") h)]
    (map (fn [i]
           (/ (tonumber (h:sub i (+ i 1)) 16) 255)) [1 3 5])))

(fn rgb->hex [rgb]
  (.. "#" (str.join (map (fn [c]
                           (string.format "%02x"
                                          (math.floor (+ (* 255
                                                            (math.max 0
                                                                      (math.min 1
                                                                                c)))
                                                         0.5))))
                         rgb))))

(fn srgb->linear [c]
  (if (<= c 0.04045) (/ c 12.92) (^ (/ (+ c 0.055) 1.055) 2.4)))

;; Linear sRGB to linear Generic RGB (both D65), from their primaries; Generic
;; RGB's transfer curve is a plain 1.8 gamma. Matches macOS' own conversion
;; (NSColorSpace) to within a hundredth of a step.
(local srgb->generic-matrix
       [[0.97485 0.027295 -0.002145]
        [-0.02 1.054209 -0.034209]
        [0.001691 0.001564 0.996745]])

(fn srgb->generic [hex]
  "HEX, an sRGB colour, as the Generic RGB hex colour Hammerspoon shows the same."
  (let [lin (map srgb->linear (hex->rgb hex))]
    (rgb->hex (map (fn [row]
                     (let [v (+ (* (. row 1) (. lin 1)) (* (. row 2) (. lin 2))
                                (* (. row 3) (. lin 3)))]
                       (^ (math.max 0 (math.min 1 v)) (/ 1 1.8))))
                   srgb->generic-matrix))))

(fn mix [a b amount]
  "Hex colour A blended with B by AMOUNT (0 is A, 1 is B)."
  (rgb->hex (map (fn [x y]
                   (+ (* x (- 1 amount)) (* y amount)))
                 (hex->rgb a) (hex->rgb b))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Themes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Roles:
;;   bg border fg       panel background, its top edge and text
;;   mode-line          the help viewer's mode-line background
;;   mode-line-fg       mode-line text, and the separator above which-key
;;   key prefix dim     which-key keys (and the accent), +prefix groups and
;;                      minibuffer prompts, and secondary text
;;   selection match    the selected candidate, search matches in help
;;   error warning      error messages, and the voice HUD's paused/limit states
;;   hint-*             keyboard hint labels: bg fg border, the typed part, the
;;                      colour of each pending action and of park, and the caret
;;                      mode cursor

;; The batppuccin flavours' colours are Catppuccin's palette
;; (https://github.com/catppuccin/palette, MIT, Copyright (c) 2021 Catppuccin),
;; given roles the way Bozhidar Batsov's batppuccin.el
;; (https://github.com/bbatsov/batppuccin-emacs) gives them to faces.
(fn catppuccin [c overrides]
  "Roles for a batppuccin flavour with palette C, as batppuccin.el maps them."
  (let [roles {:bg c.base
               :border c.surface1
               :fg c.text
               :key c.mauve
               :prefix c.blue
               :dim c.overlay2
               :selection c.surface0
               :match c.surface2
               :mode-line c.surface0
               :mode-line-fg c.text
               :error c.red
               :warning c.yellow
               :hint-bg c.mauve
               :hint-fg c.base
               :hint-border c.base
               :hint-typed (mix c.mauve c.base 0.4)
               :hint-parked c.peach
               :hint-right c.sky
               :hint-double c.green
               :hint-hold c.flamingo
               :hint-hover c.yellow
               :hint-drag c.blue
               :hint-copy c.red
               :hint-caret c.teal
               :hint-cursor c.rosewater}]
    (merge roles overrides)))

(local mocha {:base "#1e1e2e"
              :surface0 "#313244"
              :surface1 "#45475a"
              :surface2 "#585b70"
              :overlay2 "#9399b2"
              :text "#cdd6f4"
              :rosewater "#f5e0dc"
              :flamingo "#f2cdcd"
              :mauve "#cba6f7"
              :red "#f38ba8"
              :peach "#fab387"
              :yellow "#f9e2af"
              :green "#a6e3a1"
              :teal "#94e2d5"
              :sky "#89dceb"
              :blue "#89b4fa"})

(local macchiato {:base "#24273a"
                  :surface0 "#363a4f"
                  :surface1 "#494d64"
                  :surface2 "#5b6078"
                  :overlay2 "#939ab7"
                  :text "#cad3f5"
                  :rosewater "#f4dbd6"
                  :flamingo "#f0c6c6"
                  :mauve "#c6a0f6"
                  :red "#ed8796"
                  :peach "#f5a97f"
                  :yellow "#eed49f"
                  :green "#a6da95"
                  :teal "#8bd5ca"
                  :sky "#91d7e3"
                  :blue "#8aadf4"})

(local frappe {:base "#303446"
               :surface0 "#414559"
               :surface1 "#51576d"
               :surface2 "#626880"
               :overlay2 "#949cbb"
               :text "#c6d0f5"
               :rosewater "#f2d5cf"
               :flamingo "#eebebe"
               :mauve "#ca9ee6"
               :red "#e78284"
               :peach "#ef9f76"
               :yellow "#e5c890"
               :green "#a6d189"
               :teal "#81c8be"
               :sky "#99d1db"
               :blue "#8caaee"})

(local latte {:base "#eff1f5"
              :surface0 "#ccd0da"
              :surface1 "#bcc0cc"
              :surface2 "#acb0be"
              :overlay2 "#7c7f93"
              :text "#4c4f69"
              :rosewater "#dc8a78"
              :flamingo "#dd7878"
              :mauve "#8839ef"
              :red "#d20f39"
              :peach "#fe640b"
              :yellow "#df8e1d"
              :green "#40a02b"
              :teal "#179299"
              :sky "#04a5e5"
              :blue "#1e66f5"})

;; The colours of Ian Y.E. Pan's tron-legacy-theme.el
;; (https://github.com/ianyepan/tron-legacy-emacs-theme) with its default options.
(local tron {:bg "#000000"
             :fg1 "#B0CCDC"
             :fg2 "#BBCCDD"
             :fg4 "#CBECFF"
             :bg3 "#1B324B"
             :bg4 "#2B4255"
             :mode-line-bg "#3D5666"
             :comment "#5A7387"
             :accent "#FFFFFF"
             :cursor "#B0CCDC"
             :str "#387AAA"
             :yellow "#DEB45B"
             :bluegreen "#4BB5BE"
             :magenta "#B62D66"
             :blue "#8Fd4FF"
             :lightred "#FF7DBB"
             :lightblue "#A0DCFF"
             :lightgreen "#BBF0EF"})

(local themes {:batppuccin-mocha {:description "darkest, soothing pastels"
                                  ;; Selection and match keep the shades this config always had.
                                  :colors (catppuccin mocha
                                                      {:selection "#3a3d51"
                                                       :mode-line "#3a3d51"
                                                       :match "#4b4f6f"})}
               :batppuccin-macchiato {:description "dark, soothing pastels"
                                      :colors (catppuccin macchiato)}
               :batppuccin-frappe {:description "medium-dark, soothing pastels"
                                   :colors (catppuccin frappe)}
               :batppuccin-latte {:description "light, soothing pastels"
                                  :colors (catppuccin latte)}
               :tron-legacy {:description "dark, the Grid's cyan on black"
                             :colors {:bg tron.bg
                                      :border tron.bg4
                                      :fg tron.fg1
                                      ;; keywords for keys; minibuffer-prompt's blue-green for prompts
                                      :key tron.blue
                                      :prefix tron.bluegreen
                                      :dim tron.comment
                                      :selection tron.bg3
                                      :match tron.bg4
                                      :mode-line tron.mode-line-bg
                                      :mode-line-fg tron.fg4
                                      :error tron.lightred
                                      :warning tron.yellow
                                      :hint-bg tron.blue
                                      :hint-fg tron.bg
                                      :hint-border tron.bg
                                      :hint-typed (mix tron.blue tron.bg 0.4)
                                      :hint-parked tron.yellow
                                      :hint-right tron.lightgreen
                                      :hint-double tron.bluegreen
                                      :hint-hold tron.lightred
                                      :hint-hover tron.accent
                                      :hint-drag tron.str
                                      :hint-copy tron.magenta
                                      :hint-caret tron.lightblue
                                      :hint-cursor tron.cursor}}})

(local names (sort (keys themes)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Themes derived from Emacs' faces
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(fn derive [c]
  "Roles for an Emacs theme not defined here, from C, the colours of its faces
  (see `spacehammer--theme-faces`); missing ones are made from fg and bg."
  (let [bg (or c.bg "#000000")
        fg (or c.fg "#ffffff")
        key (or c.key c.blue fg)
        red (or c.red c.error (mix fg "#ff0000" 0.6))
        yellow (or c.yellow c.warning (mix fg "#ffcc00" 0.6))
        cyan (or c.cyan key)]
    {: bg
     : fg
     : key
     :border (mix bg fg 0.2)
     :prefix (or c.prefix key)
     :dim (or c.dim (mix fg bg 0.4))
     :selection (or c.selection (mix bg fg 0.12))
     :match (or c.match (mix bg fg 0.25))
     :mode-line (or c.mode-line (mix bg fg 0.12))
     :mode-line-fg (or c.mode-line-fg fg)
     :error (or c.error red)
     :warning (or c.warning yellow)
     :hint-bg key
     :hint-fg bg
     :hint-border bg
     :hint-typed (mix key bg 0.4)
     :hint-parked (mix red yellow 0.5)
     :hint-right cyan
     :hint-double (or c.green cyan)
     :hint-hold (or c.magenta red)
     :hint-hover yellow
     :hint-drag (or c.blue key)
     :hint-copy red
     :hint-caret (mix cyan (or c.green cyan) 0.5)
     :hint-cursor (or c.cursor fg)}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Applying
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local palette {})
(local shown (atom nil))
(local appearance-watcher (atom nil))
;; What Emacs last pushed: {:name theme :colors {role hex}}.
(local emacs (atom (or (hs.settings.get emacs-setting) {})))

(fn dark? []
  (= (hs.host.interfaceStyle) :Dark))

(fn emacs-theme []
  "What following Emacs shows: its theme when defined here, else `emacs`, the
  one derived from its faces, or without word from Emacs the fallback."
  (let [{: name : colors} (deref emacs)]
    (if (. themes name) name
        colors :emacs
        fallback)))

(fn resolve [name]
  "The theme NAME shows: NAME itself, the one for the appearance for `auto`,
  or for `emacs` Emacs' (`emacs` again when derived from its faces)."
  (if (= name :auto) (. auto-themes (if (dark?) :dark :light))
      (= name :emacs) (emacs-theme)
      name))

(fn valid? [name]
  (or (= name :auto) (= name :emacs) (not= (. themes name) nil)))

(fn selected []
  "The chosen theme's name, possibly `auto` or `emacs`."
  (let [name (hs.settings.get setting)]
    (if (and name (valid? name)) name default)))

(fn show [name]
  "Fill `palette` with the colours of NAME (or what `auto` or `emacs` resolve to)."
  (let [name (resolve name)
        colors (if (. themes name)
                   (. themes name :colors)
                   (derive (. (deref emacs) :colors)))]
    ;; In place: other modules hold `palette`.
    (doseq [[k] palette] (tset palette k nil))
    (doseq [[k v] colors] (tset palette k (srgb->generic v)))
    (reset! shown name)
    name))

(fn from-emacs [name colors]
  "Called by Emacs (spacehammer.el) with its theme NAME (\"\" for none) and the
  COLORS of its faces; shown when following Emacs."
  (reset! emacs {:name (if (= name "") nil name) : colors})
  (hs.settings.set emacs-setting (deref emacs))
  (when (= (selected) :emacs) (show :emacs)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Watching
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(local emacs-watcher (atom nil))
(local connect-timer (atom nil))

(fn connect-emacs [?tries]
  "Turn on spacehammer-theme-sync-mode in Emacs, which pushes its theme now and
  on every change. Emacs' server may still be starting, so try again a few times."
  (when-let [timer (deref connect-timer)] (: timer :stop)
            (reset! connect-timer nil))
  (let [tries (or ?tries 1)
        {: emacsclient} (require :emacs)]
    (when (hs.application.get :org.gnu.Emacs)
      (emacsclient [:-e
                    (string.format "(progn (unless (fboundp 'spacehammer-theme-sync-mode) (load %q nil t)) (spacehammer-theme-sync-mode 1) t)"
                                   (.. hs.configdir :/spacehammer.el))]
                   (fn [code]
                     (when (and code (not= code 0) (< tries 15))
                       (reset! connect-timer
                               (hs.timer.doAfter 2 #(connect-emacs (+ tries 1))))))))))

(fn watch []
  (when (not (deref appearance-watcher))
    (reset! appearance-watcher (doto (hs.distributednotifications.new ;; The appearance can still read as the old one right away.
                                                                      #(hs.timer.doAfter 0.3
                                                                                         #(when (= (selected)
                                                                                                   :auto)
                                                                                            (show :auto)))
                                                                      :AppleInterfaceThemeChangedNotification)
                                 (: :start))))
  (when (not (deref emacs-watcher))
    (reset! emacs-watcher (doto (hs.application.watcher.new (fn [name event]
                                                              (when (and (= name
                                                                            :Emacs)
                                                                         (= event
                                                                            hs.application.watcher.launched)
                                                                         (= (selected)
                                                                            :emacs))
                                                                (connect-emacs))))
                            (: :start)))))

(fn set-theme [name]
  "Switch to theme NAME (or `auto` or `emacs`) and remember it across reloads."
  (assert (valid? name) (.. "No such theme: " (tostring name)))
  (hs.settings.set setting name)
  (when (= name :emacs) (connect-emacs))
  (show name))

(watch)
(show (selected))
(when (= (selected) :emacs)
  ;; After the config has loaded, so requiring emacs.fnl can't be circular.
  (reset! connect-timer (hs.timer.doAfter 0 #(connect-emacs))))

{: palette
 : names
 : themes
 : auto-themes
 : selected
 :current (fn [] "The name of the theme shown." (deref shown))
 :emacs-theme (fn [] "The name of Emacs' theme, as it last said."
                (. (deref emacs) :name))
 : show
 : set-theme
 : resolve
 : from-emacs
 : connect-emacs
 : derive
 : srgb->generic
 : mix}
