"Act on the text selected in any app, like embark-act: search the web for
it, open it as a URL or path, calculate it, show it in large type, edit it in
Emacs or ask ChatGPT about it"

(require-macros :lib.clojure)
(ns embark
  (:require [lib.core :refer [map concat atom deref reset! swap!]]
            [lib.string :as str]
            [lib.minibuffer :as minibuffer]
            [lib.large-type :as large-type]
            [clipboard]
            [launcher]))

(def copy-timeout 0.6)
(def poll-interval 0.05)
(def prompt-chars 40)

;; Kept here so that pending timers aren't garbage collected.
(def timer (atom nil))

(defn poll
  "Call ON-READY once READY? holds, checking every poll-interval, or
  ON-TIMEOUT after SECONDS."
  [ready? on-ready on-timeout seconds]
  (let [waited (atom 0)
        stop #(: (deref timer) :stop)]
    (when (deref timer) (stop))
    (reset! timer (hs.timer.doEvery
                   poll-interval
                   (fn []
                     (swap! waited #(+ $1 poll-interval))
                     (cond
                       (ready?) (do (stop) (on-ready))
                       (>= (deref waited) seconds) (do (stop) (on-timeout))))))))

;; Getting the selection ============================
;; ==================================================

(defn ax-selection
  "The selected text of the focused element, for apps that expose it."
  []
  (let [system (hs.axuielement.systemWideElement)
        (_ element) (pcall #(system:attributeValue :AXFocusedUIElement))
        (_ text) (when element
                   (pcall #(element:attributeValue :AXSelectedText)))]
    (when (and (= (type text) :string) (not= text "")) text)))

(defn borrow-clipboard
  "Call F with the clipboard to use as it likes, then put back what it held
  and call THEN; the clipboard history doesn't see any of it."
  [f then]
  (let [saved (hs.pasteboard.readAllData)]
    (clipboard.ignore-for (+ copy-timeout 1))
    (f (fn [...]
         (if (next saved)
             (hs.pasteboard.writeAllData saved)
             (hs.pasteboard.clearContents))
         (then ...)))))

(defn copy-selection
  "Call CALLBACK with the text that Cmd-C copies from the frontmost app, or nil."
  [callback]
  (borrow-clipboard
   (fn [restore]
     (let [count (hs.pasteboard.changeCount)]
       (hs.eventtap.keyStroke [:cmd] :c 0)
       (poll #(not= (hs.pasteboard.changeCount) count)
             #(restore (hs.pasteboard.getContents))
             #(restore nil)
             copy-timeout)))
   callback))

(defn selection
  "Call CALLBACK with the selected text and where it came from."
  [callback]
  (let [text (ax-selection)]
    (if text
        (callback text :selection)
        (copy-selection
         (fn [copied]
           (if (and copied (not= copied ""))
               (callback copied :selection)
               (let [clip (hs.pasteboard.getContents)]
                 (callback (when (not= clip "") clip) :clipboard))))))))

;; Actions ==========================================
;; ==================================================

(defn open [...]
  (: (hs.task.new "/usr/bin/open" nil [...]) :start))

(defn path-of [text]
  (let [path (: (str.trim text) :gsub "^~" (os.getenv :HOME))]
    (when (and (path:match "^/") (hs.fs.attributes path)) path)))

(defn count-words [text]
  (let [text (text:gsub "\r\n?" "\n")
        (_ lines) (text:gsub "\n" "")
        (_ words) (text:gsub "%S+" "")]
    (minibuffer.message
     (string.format "%d line%s, %d word%s, %d character%s"
                    (+ lines 1) (if (= lines 0) "" "s")
                    words (if (= words 1) "" "s")
                    (utf8.len text) (if (= (utf8.len text) 1) "" "s")))))

(defn elisp-string [text]
  (.. "\"" (: (text:gsub "\\" "\\\\") :gsub "\"" "\\\"") "\""))

(defn edit-in-emacs
  "Open TEXT in a new Emacs buffer."
  [text]
  ((. (require :emacs) :emacsclient)
   ["-n" "-e"
    (.. "(progn (select-frame-set-input-focus (selected-frame))"
        " (switch-to-buffer (generate-new-buffer \"*selection*\"))"
        " (insert " (elisp-string text) ") (goto-char (point-min)))")])
  (hs.timer.doAfter 0.2 #(hs.application.launchOrFocus :Emacs)))

(defn paste [text]
  (borrow-clipboard
   (fn [restore]
     (hs.pasteboard.setContents text)
     (hs.eventtap.keyStroke [:cmd] :v 0)
     ;; Give the app time to read the clipboard before it is restored.
     (hs.timer.doAfter 0.3 restore))
   #nil))

(defn ask-chatgpt
  "Put TEXT in the ChatGPT composer as a draft, without sending it."
  [text]
  (let [cold? (not (hs.application.get :ChatGPT))]
    (hs.application.launchOrFocus :ChatGPT)
    (poll #(let [app (hs.application.frontmostApplication)]
             (and app (= (app:name) :ChatGPT) (app:focusedWindow)))
          ;; A freshly launched app takes a while to load the conversation.
          #((. (require :chatgpt) :focus-composer) #(paste text)
                                                   (when cold? 15))
          #(minibuffer.message "ChatGPT didn't come up")
          10)))

(defn action
  "A minibuffer candidate titled TITLE which runs F."
  [title annotation f]
  {:text title :annotation (or annotation "") :run f})

(defn actions-for [text]
  (let [url (launcher.url-of text)
        path (path-of text)
        value (launcher.calculate text)
        encoded (: (hs.http.encodeForQuery text) :gsub "%%" "%%%%")]
    (concat
     (when path
       [(action "Open" path #(open path))
        (action "Reveal in Finder" path #(open "-R" path))
        (action "Open in Emacs" path
                #(do ((. (require :emacs) :emacsclient) ["-n" path])
                     (hs.timer.doAfter 0.2 #(hs.application.launchOrFocus :Emacs))))])
     (when (and url (not path))
       [(action "Open URL" url #(open url))])
     (when value
       [(action (.. "Copy Result " value) "calculate"
                #(do (hs.pasteboard.setContents value)
                     (minibuffer.message (.. "Copied " value))))])
     (map (fn [search]
            (let [search-url (search.url:gsub "%%s" encoded)]
              (action (.. "Search " search.name) search.keyword #(open search-url))))
          launcher.web-searches)
     [(action "Copy" nil #(do (hs.pasteboard.setContents text)
                              (minibuffer.message "Copied")))
      (action "Large Type" nil #(large-type.show text))
      (action "Count Words" nil #(count-words text))
      (action "Edit in Emacs" nil #(edit-in-emacs text))
      (action "Ask ChatGPT" "draft" #(ask-chatgpt text))])))

(defn label [text]
  (let [line (str.trim (pick-values 1 (text:gsub "%s+" " ")))]
    (if (> (utf8.len line) prompt-chars)
        (.. (line:sub 1 (- (or (utf8.offset line (+ prompt-chars 1)) 0) 1)) "…")
        line)))

(defn act
  "Choose an action for the selected text, or the clipboard without one."
  []
  (selection
   (fn [text source]
     (if-not text
         (minibuffer.message "No selection")
         (minibuffer.completing-read
          (.. "Act on " (if (= source :clipboard) "clipboard " "")
              "“" (label text) "”: ")
          (actions-for text)
          {:on-accept (fn [c] (when c (c.run)))})))))

{: act
 : selection}
