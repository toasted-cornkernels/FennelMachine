"
Create a vim mode for any text editor!
- Modal editing like NORMAL, VISUAL, and INSERT mode.
- vim key navigation like hjkl
- Displays a box to display which mode you are in
- Largely experimental

TODO: Create another state machine system to support key chords for bindings
      like gg -> scroll to top of document.
      - Should work a lot like the menu modal state machine where you can
        endlessly enter recursive submenus
"

(require-macros :lib.clojure)
(ns vim
  (:require [lib.core :refer [atom deref reset! add-watch get-in]]
            [lib.statemachine :as statemachine]
            [lib.bind :refer [bind-keys]]))

(def log (hs.logger.new "vim.fnl" "debug"))

(def fsm (atom nil))

;; Box shapes for displaying current mode
(def shape {:x 900
            :y 900
            :h 40
            :w 180})
(def text (hs.drawing.text shape ""))
(def box (hs.drawing.rectangle shape))

(: text :setBehaviorByLabels [:canJoinAllSpaces
                              :transient])

(: box :setBehaviorByLabels [:canJoinAllSpaces
                             :transient])

(: text :setLevel :overlay)
(: box :setLevel :overlay)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Action dispatch functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn disable []
  (when-let [machine (deref fsm)]
    (machine.send :disable)))

(defn enable []
  (when-let [machine (deref fsm)]
    (machine.send :enable)))

(defn normal []
  (when-let [machine (deref fsm)]
    (machine.send :normal)))

(defn visual []
  (when-let [machine (deref fsm)]
    (machine.send :visual)))

(defn insert []
  (when-let [machine (deref fsm)]
    (machine.send :insert)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers, Utils & Config
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def ignore-fx (atom false))

(defn keystroke [target-mods target-key]
  (reset! ignore-fx true)
  (hs.eventtap.keyStroke (or target-mods []) target-key 10000)
  (hs.timer.doAfter 0.1 (fn [] (reset! ignore-fx false))))

(defn key-fn [target-mods target-key]
  (fn [] (keystroke target-mods target-key)))

(def bindings
       {:normal [{:key :h
                  :action (key-fn [] :left)
                  :repeat true}
                 {:key :j
                  :action (key-fn [] :down)
                  :repeat :true}
                 {:key :k
                  :action (key-fn [] :up)
                  :repeat true}
                 {:key :l
                  :action (key-fn [] :right)
                  :repeat true}
                 {:mods [:shift]
                  :key :i
                  :action (fn []
                            (insert)
                            (keystroke [:ctrl] :a))}
                 {:key :i
                  :action insert}
                 {:key :a
                  :action (fn []
                            (insert)
                            (keystroke nil :right))}
                 {:mods [:shift]
                  :key :a
                  :action (fn []
                            (insert)
                            (keystroke [:ctrl] :e))}
                 {:key :v
                  :action visual}
                 {:mods [:shift]
                  :key :v
                  :action (fn []
                            (keystroke [:cmd] :left)
                            (keystroke [:shift :cmd] :right)
                            (visual))}
                 {:key :/
                  :action (key-fn [:cmd] :f)}
                 {:key :x
                  :action (key-fn nil :forwarddelete)}
                 {:key :o
                  :action (fn []
                            (keystroke [:cmd] :right)
                            (keystroke [:alt] :return)
                            (insert))}
                 {:mods [:shift]
                  :key :o
                  :action (fn []
                            (keystroke [:cmd] :left)
                            (keystroke [:alt] :return)
                            (keystroke nil :left)
                            (insert))}
                 {:key :p
                  :action (key-fn [:cmd] :v)}
                 {:key :0
                  :action (key-fn [:cmd] :left)}
                 {:mods [:shift]
                  :key :4
                  :action (key-fn [:cmd] :right)}
                 {:mods [:ctrl]
                  :key :u
                  :action (key-fn nil :pageup)}
                 {:mods [:ctrl]
                  :key :d
                  :action (key-fn nil :pagedown)}
                 {:mods [:shift]
                  :key :g
                  :action (key-fn [:cmd] :down)}
                 {:key :b
                  :action (key-fn [:alt] :left)}
                 {:key :w
                  :action (fn []
                            (keystroke [:alt] :right)
                            (keystroke nil :right))}
                 {:key :u
                  :action (key-fn [:cmd] :z)}
                 {:mods [:ctrl]
                  :key :r
                  :action (key-fn [:cmd :shift] :z)}
                 {:key :c
                  :action (fn []
                            (keystroke [] :forwarddelete)
                            (insert))}
                 {:mods [:shift]
                  :key :d
                  :action (fn []
                            (keystroke [:cmd] :left)
                            (keystroke [:shift :cmd] :right)
                            (keystroke nil :delete)
                            (keystroke nil :delete))}
                 {:mods [:shift]
                  :key :c
                  :action (fn []
                            (keystroke [:cmd] :left)
                            (keystroke [:shift :cmd] :right)
                            (keystroke nil :delete)
                            (insert))}
                 {:key :s
                  :action (fn []
                            (keystroke nil :forwarddelete)
                            (insert))}
                 {:mods [:ctrl]
                  :key :h
                  :action "windows:jump-window-left"}
                 {:mods [:ctrl]
                  :key :j
                  :action "windows:jump-window-below"}
                 {:mods [:ctrl]
                  :key :k
                  :action "windows:jump-window-above"}
                 {:mods [:ctrl]
                  :key :l
                  :action "windows:jump-window-right"}]
        :insert [{:key :ESCAPE
                  :action normal}]
        :visual [{:key :ESCAPE
                  :action (fn []
                            (keystroke nil :left)
                            (normal))}
                 {:key :h
                  :action (key-fn [:shift] :left)}
                 {:key :j
                  :action (key-fn [:shift] :down)}
                 {:key :k
                  :action (key-fn [:shift] :up)}
                 {:key :l
                  :action (key-fn [:shift] :right)}
                 {:key :y
                  :action (key-fn [:cmd]   :c)}
                 {:key :x
                  :action (key-fn nil :delete)}
                 {:key :c
                  :action (fn []
                            (keystroke [] :delete)
                            (insert))}
                 {:key :b
                  :action (key-fn [:shift :alt] :left)}
                 {:key :w
                  :action (fn []
                            (keystroke [:shift :alt] :right)
                            (keystroke [:shift] :right))}
                 {:key :0
                  :action (key-fn [:shift :cmd] :left)}
                 {:mods [:shift]
                  :key :4
                  :action (key-fn [:shift :cmd] :right)}]})

(defn create-screen-watcher [f]
  (let [watcher (hs.screen.watcher.newWithActiveScreen f)]
    (: watcher :start)
    (fn destroy []
      (: watcher :stop))))

(defn state-box [label]
  (let [frame (: (hs.screen.mainScreen) :fullFrame)
        x frame.x
        y frame.y
        width frame.w
        height frame.h
        coords {:x (+ x (- width shape.w))
                :y (+ y (- height shape.h))
                :h shape.h
                :w shape.w}]
    (: box :setFillColor {:hex "#000"
                          :alpha 0.8})
    (: box :setFill true)
    (: text :setTextColor {:hex "#FFF"
                           :alpha 1.0})
    (: text :setFrame coords)
    (: box :setFrame coords)
    (: text :setText label)
    (cond
      (= label :Normal) (: text :setTextColor {:hex "#999"
                                               :alpha 0.8})
      (= label :Insert) (: text :setTextColor {:hex "#0F0"
                                               :alpha 0.8})
      (= label :Visual) (: text :setTextColor {:hex "#F0F"
                                               :alpha 0.8}))
    (: text :setTextStyle {:alignment :center})
    (: box :show)
    (: text :show))
  box)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Side Effects
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn enter-normal-mode [state extra]
  (state-box "Normal")
  (bind-keys bindings.normal))

(defn enter-insert-mode [state extra]
  (state-box "Insert")
  (bind-keys bindings.insert))

(defn enter-visual-mode [state extra]
  (state-box "Visual")
  (bind-keys bindings.visual))

(defn disable-vim-mode [state extra]
  (: box :hide)
  (: text :hide))

(def vim-effect
       (statemachine.effect-handler
        {:enter-normal-mode enter-normal-mode
         :enter-insert-mode enter-insert-mode
         :enter-visual-mode enter-visual-mode
         :disable-vim-mode disable-vim-mode}))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Transitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn disabled->normal [state data]
  (when (get-in state [:context :config :vim :enabled])
    {:state {:current-state :normal
             :context state.context}
     :effect :enter-normal-mode}))

(defn normal->insert [state data]
  {:state {:current-state :insert
           :context state.context}
   :effect :enter-insert-mode})

(defn normal->visual [state data]
  {:state {:current-state :visual
           :context state.context}
   :effect :enter-visual-mode})

(defn ->disabled [state data]
  {:state {:current-state :disabled
           :context state.context}
   :effect :disable-vim-mode})

(defn insert->normal [state data]
  {:state {:current-state :normal
           :context state.context}
   :effect :enter-normal-mode})

(defn visual->normal [state data]
  {:state {:current-state :normal
           :context state.context}
   :effect :enter-normal-mode})


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; States
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def states
       {:disabled {:enable  disabled->normal}
        :normal   {:insert  normal->insert
                   :visual  normal->visual
                   :disable ->disabled}
        :insert   {:normal  insert->normal
                   :disable ->disabled}
        :visual   {:normal  visual->normal
                   :disable ->disabled}})


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Watchers & Logging
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn log-updates [machine]
  (add-watch machine.state :logger
             (fn [state]
               (log.f "Vim mode: %s" state.current-state))))

(defn watch-screen [machine active-screen-changed]
  (let [state (deref machine.state)]
    (when (not= state.current-state :disabled)
      (state-box state.current-state))))

;; (fn log-key
;;   [event]
;;   (let [key-code (: event :getKeyCode)
;;         flags (: event :getFlags)
;;         key-char (. hs.keycodes.map key-code)]
;;     (values false {})))

;; (let [types hs.eventtap.event.types
;;       tap (hs.eventtap.new [types.keyDown]
;;                            log-key)]
;;   (: tap :start))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialize
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn init
  "
  Initialize vim mode only enables it if {:vim {:enabled true}} is in config.fnl
  Takes config.fnl table
  Performs side-effects:
  - Creates a state machine to track which mode we are in and switch bindings
    accordingly
  - Creates a screen watcher so it can move the mode UI to the currently active
    screen.
  Returns function to cleanup watcher resources
  "
  [config]
  (let [template {:state {:current-state :disabled
                          :context {:config config}}
                  :states states}
        machine (statemachine.new template)
        stop-screen-watcher (create-screen-watcher
                             (partial watch-screen machine))]
    (reset! fsm machine)
    (machine.subscribe vim-effect)
    (log-updates machine)
    (when (get-in config [:vim :enabled])
      (enable))
    (fn []
      (stop-screen-watcher))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exports
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

{: init
 : disable
 : enable}
