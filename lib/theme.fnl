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
(ns lib.theme
  (:require [lib.core :refer [atom deref reset! map keys merge sort]]
            [lib.string :as str]))

(def setting :theme)
(def emacs-setting :theme.emacs)
(def default :emacs)
(def fallback :batppuccin-mocha)
(def auto-themes {:dark :tron-legacy :light :batppuccin-latte})


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Colours
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn hex->rgb [hex]
  (let [h (hex:gsub "^#" "")
        h (if (= (length h) 3) (h:gsub "." "%0%0") h)]
    (map (fn [i] (/ (tonumber (h:sub i (+ i 1)) 16) 255)) [1 3 5])))

(defn rgb->hex [rgb]
  (.. "#" (str.join (map (fn [c]
                           (string.format "%02x" (math.floor (+ (* 255 (math.max 0 (math.min 1 c))) 0.5))))
                         rgb))))

(defn srgb->linear [c]
  (if (<= c 0.04045) (/ c 12.92) (^ (/ (+ c 0.055) 1.055) 2.4)))

;; Linear sRGB to linear Generic RGB (both D65), from their primaries; Generic
;; RGB's transfer curve is a plain 1.8 gamma. Matches macOS' own conversion
;; (NSColorSpace) to within a hundredth of a step.
(def srgb->generic-matrix [[0.974850 0.027295 -0.002145]
                             [-0.020000 1.054209 -0.034209]
                             [0.001691 0.001564 0.996745]])

(defn srgb->generic
  "HEX, an sRGB colour, as the Generic RGB hex colour Hammerspoon shows the same."
  [hex]
  (let [lin (map srgb->linear (hex->rgb hex))]
    (rgb->hex (map (fn [row]
                     (let [v (+ (* (. row 1) (. lin 1)) (* (. row 2) (. lin 2))
                                (* (. row 3) (. lin 3)))]
                       (^ (math.max 0 (math.min 1 v)) (/ 1 1.8))))
                   srgb->generic-matrix))))

(defn mix
  "Hex colour A blended with B by AMOUNT (0 is A, 1 is B)."
  [a b amount]
  (rgb->hex (map (fn [x y] (+ (* x (- 1 amount)) (* y amount)))
                 (hex->rgb a)
                 (hex->rgb b))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Themes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Roles:
;;   bg border fg       panel background, its top edge and text
;;   key prefix dim     which-key keys (and the accent), +prefix groups and
;;                      minibuffer prompts, and secondary text
;;   selection match    the selected candidate, search matches in help
;;   mode-line          the help viewer's mode line
;;   error warning      error messages, and the voice HUD's paused/limit states
;;   hint-*             keyboard hint labels: bg fg border, the typed part, the
;;                      colour of each pending action and of park, and the caret
;;                      mode cursor

(defn catppuccin
  "Roles for a batppuccin flavour with palette C, as batppuccin.el maps them."
  [c overrides]
  (let [roles {:bg c.base :border c.surface1 :fg c.text
               :key c.mauve :prefix c.blue :dim c.overlay2
               :selection c.surface0 :match c.surface2 :mode-line c.surface0
               :error c.red :warning c.yellow
               :hint-bg c.mauve :hint-fg c.base :hint-border c.base
               :hint-typed (mix c.mauve c.base 0.4)
               :hint-parked c.peach :hint-right c.sky :hint-double c.green
               :hint-hold c.flamingo :hint-hover c.yellow :hint-drag c.blue
               :hint-copy c.red :hint-caret c.teal :hint-cursor c.rosewater}]
    (merge roles overrides)))

(def mocha {:base "#1e1e2e" :surface0 "#313244" :surface1 "#45475a"
              :surface2 "#585b70" :overlay2 "#9399b2" :text "#cdd6f4"
              :rosewater "#f5e0dc" :flamingo "#f2cdcd" :mauve "#cba6f7"
              :red "#f38ba8" :peach "#fab387" :yellow "#f9e2af" :green "#a6e3a1"
              :teal "#94e2d5" :sky "#89dceb" :blue "#89b4fa"})

(def latte {:base "#eff1f5" :surface0 "#ccd0da" :surface1 "#bcc0cc"
              :surface2 "#acb0be" :overlay2 "#7c7f93" :text "#4c4f69"
              :rosewater "#dc8a78" :flamingo "#dd7878" :mauve "#8839ef"
              :red "#d20f39" :peach "#fe640b" :yellow "#df8e1d" :green "#40a02b"
              :teal "#179299" :sky "#04a5e5" :blue "#1e66f5"})

;; tron-legacy-theme.el with its default options.
(def tron {:bg "#000000" :fg1 "#B0CCDC" :fg2 "#BBCCDD" :bg3 "#1B324B"
             :bg4 "#2B4255" :mode-line-bg "#3D5666" :comment "#5A7387"
             :accent "#FFFFFF" :cursor "#B0CCDC" :str "#387AAA"
             :yellow "#DEB45B" :bluegreen "#4BB5BE" :magenta "#B62D66"
             :blue "#8Fd4FF" :lightred "#FF7DBB" :lightblue "#A0DCFF"
             :lightgreen "#BBF0EF"})

(def themes
       {:batppuccin-mocha
        {:description "dark, soothing pastels"
         ;; Selection and match keep the shades this config always had.
         :colors (catppuccin mocha {:selection "#3a3d51" :mode-line "#3a3d51"
                                    :match "#4b4f6f"})}
        :batppuccin-latte
        {:description "light, soothing pastels"
         :colors (catppuccin latte)}
        :tron-legacy
        {:description "dark, the Grid's cyan on black"
         :colors {:bg tron.bg :border tron.bg4 :fg tron.fg1
                  ;; keywords for keys; minibuffer-prompt's blue-green for prompts
                  :key tron.blue :prefix tron.bluegreen :dim tron.comment
                  :selection tron.bg3 :match tron.bg4 :mode-line tron.mode-line-bg
                  :error tron.lightred :warning tron.yellow
                  :hint-bg tron.blue :hint-fg tron.bg :hint-border tron.bg
                  :hint-typed (mix tron.blue tron.bg 0.4)
                  :hint-parked tron.yellow :hint-right tron.lightgreen
                  :hint-double tron.bluegreen :hint-hold tron.lightred
                  :hint-hover tron.accent :hint-drag tron.str
                  :hint-copy tron.magenta :hint-caret tron.lightblue
                  :hint-cursor tron.cursor}}})

(def names (sort (keys themes)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Themes derived from Emacs' faces
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn derive
  "Roles for an Emacs theme not defined here, from C, the colours of its faces
  (see `spacehammer--theme-faces`); missing ones are made from fg and bg."
  [c]
  (let [bg (or c.bg "#000000")
        fg (or c.fg "#ffffff")
        key (or c.key c.blue fg)
        red (or c.red c.error (mix fg "#ff0000" 0.6))
        yellow (or c.yellow c.warning (mix fg "#ffcc00" 0.6))
        cyan (or c.cyan key)]
    {: bg : fg : key
     :border (mix bg fg 0.2)
     :prefix (or c.prefix key)
     :dim (or c.dim (mix fg bg 0.4))
     :selection (or c.selection (mix bg fg 0.12))
     :match (or c.match (mix bg fg 0.25))
     :mode-line (or c.mode-line (mix bg fg 0.12))
     :error (or c.error red)
     :warning (or c.warning yellow)
     :hint-bg key :hint-fg bg :hint-border bg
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

(def palette {})
(def shown (atom nil))
(def appearance-watcher (atom nil))
;; What Emacs last pushed: {:name theme :colors {role hex}}.
(def emacs (atom (or (hs.settings.get emacs-setting) {})))

(defn dark? []
  (= (hs.host.interfaceStyle) :Dark))

(defn emacs-theme
  "What following Emacs shows: its theme when defined here, else `emacs`, the
  one derived from its faces, or without word from Emacs the fallback."
  []
  (let [{: name : colors} (deref emacs)]
    (cond (. themes name) name
          colors :emacs
          :else fallback)))

(defn resolve
  "The theme NAME shows: NAME itself, the one for the appearance for `auto`,
  or for `emacs` Emacs' (`emacs` again when derived from its faces)."
  [name]
  (cond (= name :auto) (. auto-themes (if (dark?) :dark :light))
        (= name :emacs) (emacs-theme)
        :else name))

(defn valid? [name]
  (or (= name :auto) (= name :emacs) (not= (. themes name) nil)))

(defn selected
  "The chosen theme's name, possibly `auto` or `emacs`."
  []
  (let [name (hs.settings.get setting)]
    (if (and name (valid? name)) name default)))

(defn show
  "Fill `palette` with the colours of NAME (or what `auto` or `emacs` resolve to)."
  [name]
  (let [name (resolve name)
        colors (if (. themes name)
                   (. themes name :colors)
                   (derive (. (deref emacs) :colors)))]
    ;; In place: other modules hold `palette`.
    (doseq [[k] palette] (tset palette k nil))
    (doseq [[k v] colors] (tset palette k (srgb->generic v)))
    (reset! shown name)
    name))

(defn from-emacs
  "Called by Emacs (spacehammer.el) with its theme NAME (\"\" for none) and the
  COLORS of its faces; shown when following Emacs."
  [name colors]
  (reset! emacs {:name (if (= name "") nil name) : colors})
  (hs.settings.set emacs-setting (deref emacs))
  (when (= (selected) :emacs) (show :emacs)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Watching
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def emacs-watcher (atom nil))
(def connect-timer (atom nil))

(defn connect-emacs
  "Turn on spacehammer-theme-sync-mode in Emacs, which pushes its theme now and
  on every change. Emacs' server may still be starting, so try again a few times."
  [?tries]
  (when-let [timer (deref connect-timer)]
    (: timer :stop)
    (reset! connect-timer nil))
  (let [tries (or ?tries 1)
        {: emacsclient} (require :emacs)]
    (when (hs.application.get :org.gnu.Emacs)
      (emacsclient
       ["-e" (string.format "(progn (unless (fboundp 'spacehammer-theme-sync-mode) (load %q nil t)) (spacehammer-theme-sync-mode 1) t)"
                            (.. hs.configdir "/spacehammer.el"))]
       (fn [code]
         (when (and code (not= code 0) (< tries 15))
           (reset! connect-timer
                   (hs.timer.doAfter 2 #(connect-emacs (+ tries 1))))))))))

(defn watch []
  (when-not (deref appearance-watcher)
    (reset! appearance-watcher
            (doto (hs.distributednotifications.new
                   ;; The appearance can still read as the old one right away.
                   #(hs.timer.doAfter 0.3 #(when (= (selected) :auto) (show :auto)))
                   :AppleInterfaceThemeChangedNotification)
              (: :start))))
  (when-not (deref emacs-watcher)
    (reset! emacs-watcher
            (doto (hs.application.watcher.new
                   (fn [name event]
                     (when (and (= name :Emacs)
                                (= event hs.application.watcher.launched)
                                (= (selected) :emacs))
                       (connect-emacs))))
              (: :start)))))

(defn set-theme
  "Switch to theme NAME (or `auto` or `emacs`) and remember it across reloads."
  [name]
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
