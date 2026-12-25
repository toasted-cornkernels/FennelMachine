"Slack functions to make complex or less accessible features more vim like"

(require-macros :lib.clojure)
(ns slack
  (:require [windows]))

;; Utils ============================================
;; ==================================================

(defn scroll-to-bottom []
  (windows.set-mouse-cursor-at :Slack)
  (hs.eventtap.scrollWheel [0 -20000] {}))

(defn add-reaction []
  (hs.eventtap.keyStroke [:cmd :shift] "\\"))

(defn prev-element []
  (hs.eventtap.keyStroke [:shift] :f6))

(defn next-element []
  (hs.eventtap.keyStroke nil :f6))

(defn thread
  "Start a thread on the last message. It doesn't always work, because of
   stupid Slack App inconsistency with TabIndexes"
  []
  (hs.eventtap.keyStroke [:shift] :f6)
  (hs.eventtap.keyStroke [] :right)
  (hs.eventtap.keyStroke [] :space))

(defn quick-switcher []
  (windows.activate-app "/Applications/Slack.app")
  (when-let [app (hs.application.find :Slack)]
    (hs.eventtap.keyStroke [:cmd] :t)
    (: app :unhide)))

;; Scroll to prev/next day ==========================
;; ==================================================

(defn prev-day []
  (hs.eventtap.keyStroke [:shift] :pageup))

(defn next-day []
  (hs.eventtap.keyStroke [:shift] :pagedown))

;; Scrolling functions ==============================
;; ==================================================

(defn scroll-slack [dir]
  (windows.set-mouse-cursor-at :Slack)
  (hs.eventtap.scrollWheel [0 dir] {}))

(defn scroll-up []
  (scroll-slack 3))

(defn scroll-down []
  (scroll-slack -3))

;; History ==========================================
;; ==================================================

(defn prev-history []
  (hs.eventtap.keyStroke [:cmd] "["))

(defn next-history []
  (hs.eventtap.keyStroke [:cmd] "]"))

;; Arrow keys =======================================
;; ==================================================

(defn up []
  (hs.eventtap.keyStroke nil :up))

(defn down []
  (hs.eventtap.keyStroke nil :down))

{:add-reaction     add-reaction
 :down             down
 :next-day         next-day
 :next-element     next-element
 :next-history     next-history
 :prev-day         prev-day
 :prev-element     prev-element
 :prev-history     prev-history
 :quick-switcher   quick-switcher
 :scroll-down      scroll-down
 :scroll-to-bottom scroll-to-bottom
 :scroll-up        scroll-up
 :thread           thread
 :up               up}
