"ChatGPT desktop app helpers for keyboard-only use"

(require-macros :lib.clojure)
(ns chatgpt
  (:require [lib.core :refer [some reverse atom deref reset! swap! inc]]
            [lib.modes :refer [menu-item]]))

(def log (hs.logger.new "chatgpt.fnl" "info"))

(def composer-description "Ask ChatGPT")
(def max-visited 5000)
(def max-attempts 5)
(def wake-attempts 60)
(def retry-interval 0.05)

;; Utils ============================================
;; ==================================================

(defn attr
  "Read an AX attribute, returning nil if the element has gone stale."
  [element name]
  (let [(ok value) (pcall #(: element :attributeValue name))]
    (when ok value)))

(defn visible-in?
  "Chromium keeps scrolled-out or hidden nodes in the tree with 1px frames."
  [element window-frame]
  (let [frame (attr element :AXFrame)]
    (and frame (> frame.w 1) (> frame.h 1)
         (< frame.x (+ window-frame.x window-frame.w))
         (> (+ frame.x frame.w) window-frame.x)
         (< frame.y (+ window-frame.y window-frame.h))
         (> (+ frame.y frame.h) window-frame.y))))

(defn composer? [element window-frame]
  (and (= (attr element :AXRole) :AXTextArea)
       (= (attr element :AXDescription) composer-description)
       (visible-in? element window-frame)))

(defn find-composer
  "Search WINDOW's accessibility tree for the visible message composer.
  Children are visited last-to-first: the composer sits at the bottom of the
  DOM, so this usually touches a few dozen nodes instead of the whole tree."
  [window]
  (let [window-frame (: window :frame)
        visited (atom 0)]
    (letfn [(search [element]
              (swap! visited inc)
              (cond
                (> (deref visited) max-visited) nil
                (composer? element window-frame) element
                :else (some search (reverse (or (attr element :AXChildren) [])))))]
      (search (hs.axuielement.windowElement window)))))

(defn focused? [app element]
  (= (attr (hs.axuielement.applicationElement app) :AXFocusedUIElement)
     element))

;; Focus composer ===================================
;; ==================================================

(defn focus-composer
  "Move keyboard focus to the message composer of the open conversation, then
  call ON-FOCUSED, if given. WAKE-SECONDS overrides how long to wait for the
  accessibility tree, e.g. right after launching the app.
  Setting AXFocused makes Chromium call focus() on the composer's DOM node, so
  the editor keeps its draft and restores its previous caret position. Focus
  is applied asynchronously by the renderer, hence the verify-and-retry loop,
  which also covers the composer briefly missing while a view is loading.

  Chromium only builds its web accessibility tree once an assistive client asks
  for it. If the composer is missing, AXEnhancedUserInterface is set to build
  it (AXManualAccessibility has no effect here); this takes 1-2 seconds, so the
  attribute is left on to keep later invocations instant. hs.window already
  turns it off temporarily while moving or resizing windows."
  [on-focused wake-seconds]
  (let [app (hs.application.frontmostApplication)
        limit (atom max-attempts)]
    (letfn [(wake-tree []
              (reset! limit (if wake-seconds
                                (math.ceil (/ wake-seconds retry-interval))
                                wake-attempts))
              (pcall #(: (hs.axuielement.applicationElement app)
                         :setAttributeValue :AXEnhancedUserInterface true)))
            (attempt [n]
              (when (: app :isFrontmost)
                (let [window (: app :focusedWindow)
                      composer (and window (find-composer window))]
                  (cond
                    (and composer (focused? app composer))
                    (when on-focused (on-focused))
                    (> n (deref limit))
                    (do
                      (log.w "Could not focus the composer")
                      (alert "ChatGPT composer not found"))
                    :else
                    (do
                      (if composer
                          (pcall #(: composer :setAttributeValue :AXFocused true))
                          (= (deref limit) max-attempts)
                          (wake-tree))
                      (hs.timer.doAfter retry-interval #(attempt (+ n 1))))))))]
      (when (and app (= (: app :name) :ChatGPT))
        (attempt 1)))))

(def commands
  {:chatgpt.focus-input {:title "Focus message input"
                         :fn #(focus-composer)}
   :chatgpt.new-chat {:title "New chat"
                      :fn (menu-item ["File" "New Chat"])}
   :chatgpt.new-temporary-chat {:title "New temporary chat"
                                :fn (menu-item ["File" "New Temporary Chat"])}
   :chatgpt.toggle-sidebar {:title "Toggle sidebar"
                            :fn (menu-item ["View" "Toggle Sidebar"])}})

{: focus-composer
 : commands}
