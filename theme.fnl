"
A theme picker like Emacs' consult-theme: the current theme comes first, and
moving through the candidates previews each on the minibuffer itself. RET
keeps the selected one (across reloads); C-g or ESC goes back. `emacs` follows
Emacs' theme, `auto` the macOS appearance.
"
(local minibuffer (require :lib.minibuffer))
(local theme (require :lib.theme))

(fn annotation [name]
  (if (= name :emacs)
      (.. "follows Emacs: " (or (theme.emacs-theme) "no word from it yet"))
      (= name :auto)
      (.. "follows the appearance: " theme.auto-themes.dark " / "
          theme.auto-themes.light)
      (. theme.themes name :description)))

(fn candidates []
  "`emacs`, the theme names and `auto`, the selected one first."
  (let [current (theme.selected)
        names (doto (icollect [_ name (ipairs theme.names)] name)
                (table.insert :auto)
                (table.insert 1 :emacs))
        ordered [current]]
    (each [_ name (ipairs names)]
      (when (not= name current) (table.insert ordered name)))
    (icollect [_ name (ipairs ordered)]
      {:text name :annotation (annotation name) :theme name})))

(fn pick []
  "Choose a colour theme, previewing each candidate as it is selected."
  (let [original (theme.selected)]
    (var previewed original)
    (fn preview [name]
      (when (not= name previewed)
        (set previewed name)
        (theme.show name)
        ;; Redraw the minibuffer in the theme just shown.
        (minibuffer.refresh)))
    (minibuffer.completing-read
     "Theme: " (candidates)
     {:no-repeat true
      :on-change (fn [_ selected]
                   (preview (if selected selected.theme original)))
      :on-accept (fn [candidate]
                   (if candidate
                       (do (theme.set-theme candidate.theme)
                           (minibuffer.message
                            (.. "Theme: " candidate.theme
                                (case candidate.theme
                                  :emacs (.. " (" (or (theme.emacs-theme) (theme.current)) ")")
                                  :auto (.. " (" (theme.current) ")")
                                  _ ""))))
                       (theme.show original)))
      :on-cancel #(theme.show original)})))

{: pick}
