"\nPreview commands for preview-mode, and whether it plays a slideshow.\n"

(local {: menu-item} (require :lib.modes))

(local slideshow-path [:View :Slideshow])

(fn slideshow? [app]
  "Whether APP, Preview, plays a slideshow: its window is full screen and View
  › Slideshow is disabled, as it is only while one plays (or with no window)."
  (let [win (: app :focusedWindow)
        item (and win (: win :isFullScreen)
                  (: app :findMenuItem slideshow-path))]
    (and item (not item.enabled))))

(local commands
       {:preview.slideshow {:title "Play a slideshow"
                            :fn (menu-item slideshow-path)}})

{: commands : slideshow?}
