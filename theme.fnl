"
A theme picker like Emacs' consult-theme: the current theme comes first, and
moving through the candidates previews each on the minibuffer itself. RET
keeps the selected one (across reloads); C-g or ESC goes back. `emacs` follows
Emacs' theme, `auto` the macOS appearance.
"

(local minibuffer (require :lib.minibuffer))
(local theme (require :lib.theme))
(local {: atom : deref : reset! : map : remove : concat} (require :lib.core))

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
        names (concat [:emacs] theme.names [:auto])]
    (map (fn [name] {:text name :annotation (annotation name) :theme name})
         (concat [current] (remove #(= $1 current) names)))))

(fn pick []
  "Choose a colour theme, previewing each candidate as it is selected."
  (let [original (theme.selected)
        previewed (atom original)
        preview (fn [name]
                  (when (not= name (deref previewed))
                    (reset! previewed name)
                    (theme.show name)
                    ;; Redraw the minibuffer in the theme just shown.
                    (minibuffer.refresh)))]
    (minibuffer.completing-read "Theme: " (candidates)
                                {:no-repeat true
                                 :on-change (fn [_ selected]
                                              (preview (if selected
                                                           selected.theme
                                                           original)))
                                 :on-accept (fn [candidate]
                                              (if candidate
                                                  (do
                                                    (theme.set-theme candidate.theme)
                                                    (minibuffer.message (.. "Theme: "
                                                                            candidate.theme
                                                                            (case candidate.theme
                                                                              :emacs (.. " ("
                                                                                         (or (theme.emacs-theme)
                                                                                             (theme.current))
                                                                                         ")")
                                                                              :auto (.. " ("
                                                                                        (theme.current)
                                                                                        ")")
                                                                              _ ""))))
                                                  (theme.show original)))
                                 :on-cancel #(theme.show original)})))

{: pick}
