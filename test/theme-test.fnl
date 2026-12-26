(local is (require :lib.testing.assert))
(local theme (require :lib.theme))

(fn channels [hex]
  (icollect [_ i (ipairs [2 4 6])]
    (tonumber (hex:sub i (+ i 1)) 16)))

(fn close? [a b]
  "Whether hex colours A and B differ by at most one step in each channel."
  (accumulate [ok true i x (ipairs (channels a))]
    (and ok (<= (math.abs (- x (. (channels b) i))) 1))))

(describe :Theme (fn []
                   (it "converts sRGB to Generic RGB as macOS does"
                       (fn []
                         ;; Reference values from NSColorSpace.genericRGBColorSpace.
                         (is.ok? (close? (theme.srgb->generic "#1e1e2e")
                                         "#171622")
                                 "mocha base")
                         (is.ok? (close? (theme.srgb->generic "#cba6f7")
                                         "#be90f5")
                                 "mocha mauve")
                         (is.ok? (close? (theme.srgb->generic "#89dceb")
                                         "#79d5e6")
                                 "mocha sky")
                         (is.ok? (close? (theme.srgb->generic "#9399b2")
                                         "#8186a3")
                                 "mocha overlay2")
                         (is.eq? (theme.srgb->generic "#000000") "#000000"
                                 :black)
                         (is.eq? (theme.srgb->generic "#ffffff") "#ffffff"
                                 :white)
                         (is.eq? (theme.srgb->generic "#FFF") "#ffffff"
                                 "short hex")))
                   (it "mixes colours"
                       (fn []
                         (is.eq? (theme.mix "#000000" "#ffffff" 0) "#000000"
                                 :none)
                         (is.eq? (theme.mix "#000000" "#ffffff" 1) "#ffffff"
                                 :all)
                         (is.eq? (theme.mix "#000000" "#ff8000" 0.5) "#804000"
                                 :half)))
                   (it "defines every role in every theme"
                       (fn []
                         (let [roles (icollect [k (pairs (. theme.themes
                                                            :batppuccin-mocha
                                                            :colors))]
                                       k)]
                           (each [_ name (ipairs theme.names)]
                             (each [_ role (ipairs roles)]
                               (is.ok? (. theme.themes name :colors role)
                                       (.. name " has " role)))))))
                   (it "updates the shared palette in place"
                       (fn []
                         (let [palette theme.palette
                               before (theme.current)]
                           (theme.show :tron-legacy)
                           (is.eq? palette.bg "#000000" "tron-legacy's black")
                           (is.ok? (close? palette.mode-line-fg
                                           (theme.srgb->generic "#CBECFF"))
                                   "tron-legacy's mode-line text")
                           (is.eq? (theme.current) :tron-legacy :current)
                           (theme.show :batppuccin-macchiato)
                           (is.ok? (close? palette.bg
                                           (theme.srgb->generic "#24273a"))
                                   "macchiato's base")
                           (theme.show :batppuccin-frappe)
                           (is.ok? (close? palette.key
                                           (theme.srgb->generic "#ca9ee6"))
                                   "frappe's mauve keys")
                           (theme.show :batppuccin-latte)
                           (is.eq? palette theme.palette "same table")
                           (is.ok? (close? palette.bg
                                           (theme.srgb->generic "#eff1f5"))
                                   "latte's base")
                           (is.eq? (type palette.hint-copy) :string
                                   "hint roles")
                           (theme.show before))))
                   (it "derives a theme from Emacs' faces"
                       (fn []
                         (let [full (theme.derive {:bg "#ffffff"
                                                   :fg "#000000"
                                                   :key "#0000b0"
                                                   :red "#a60000"
                                                   :green "#006800"})
                               bare (theme.derive {})]
                           (is.eq? full.hint-bg "#0000b0"
                                   "labels in the key colour")
                           (is.eq? full.hint-copy "#a60000" "copy in red")
                           (is.eq? full.border
                                   (theme.mix "#ffffff" "#000000" 0.2)
                                   "border from fg and bg")
                           (each [role (pairs (. theme.themes :batppuccin-mocha
                                                 :colors))]
                             (is.ok? (. bare role)
                                     (.. "without faces, still " role))))))
                   (it "follows Emacs with a theme defined here as is"
                       (fn []
                         (is.eq? (theme.resolve :tron-legacy) :tron-legacy
                                 :named)
                         (is.ok? (theme.resolve :emacs) "something for emacs")))
                   (it "resolves auto by the appearance"
                       (fn []
                         (let [resolved (theme.resolve :auto)]
                           (is.ok? (or (= resolved theme.auto-themes.dark)
                                       (= resolved theme.auto-themes.light))
                                   "a light or dark theme")
                           (is.eq? (theme.resolve :tron-legacy) :tron-legacy
                                   "others as they are"))))))
