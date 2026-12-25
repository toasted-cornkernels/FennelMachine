(require-macros :lib.clojure)
(ns lib.bind
  (:require [lib.hyper :as hyper]
            [lib.core :refer [includes? map constantly]]
            [lib.string :as str]))

(def log (hs.logger.new "bind.fnl" "debug"))

(defn do-action
  "
  Resolves an action string to a function in a module then runs that function.
  Takes an action string like \"lib.bind:do-action\"
  Performs side-effects.
  Returns the return value of the target function or nil if function could
  not be resolved.
  "
  [action args]
  (let [[file fn-name] (str.split action ":")
        module (require file)
        f (. module fn-name)]
    (if f
        (f (table.unpack (or args [])))
        (log.wf "Could not dispatch action %s: Function \"%s\" was not found in module \"%s\".\nEnsure the correct action is referenced in config.fnl."
                action
                fn-name
                file))))


(defn create-action-fn
  "
  Takes an action string
  Returns function to resolve and execute action.

  Example:
  (hs.timer.doAfter 1 (create-action-fn \"messages:greeting\"))
  ; Waits 1 second
  ; Looks for a function called greeting in messages.fnl
  "
  [action]
  (fn [...]
    (do-action action [...])))


(defn action->fn
  "
  Normalize an action like say from config.fnl into a function
  Takes an action either a string like \"lib.bind:action->fn\" or an actual
  function instance.
  Returns a function to perform that action or logs an error and returns
  an always true function if a function could not be found.
  "
  [action]
  (match (type action)
    :function action
    :string (create-action-fn action)
    _         (do
                (log.wf "Could not create action handler for %s"
                        (hs.inspect action))
                (constantly true))))


(defn bind-keys
  "
  Binds keys defined in config.fnl to action functions.
  Takes a list of bindings from a config.fnl menu
  Performs side-effect of binding hotkeys to action functions.
  Returns a function to remove bindings.
  "
  [items]
  (let [modal (hs.hotkey.modal.new [] nil)]
    (doseq [{:keys [key mods action repeat]} items]
      (let [mods (or mods [])
            action-fn (action->fn action)]
        (if repeat
            (: modal :bind mods key action-fn nil action-fn)
            (: modal :bind mods key nil action-fn))))
    (: modal :enter)
    (fn destroy-bindings
      []
      (when modal
        (: modal :exit)
        (: modal :delete)))))

(defn bind-global-keys
  "
  Binds keys to actions globally like pressing cmd + space to open modal menu
  Takes a list of bindings from config.fnl
  Performs side-effect of creating the key binding to a function.
  Returns a function to unbind keys.
  "
  [items]
  (map
   (fn [item]
     (let [{:key key} item
           mods (or item.mods [])
           action-fn (action->fn item.action)]
       (if (includes? mods :hyper)
           (hyper.bind key action-fn)
           (let [binding (hs.hotkey.bind mods key action-fn)]
             (fn unbind
               []
               (: binding :delete))))))
   items))

(defn unbind-global-keys
  "
  Takes a list of functions to remove a binding created by bind-global-keys
  Performs a side effect to remove binding.
  Returns nil
  "
  [bindings]
  (doseq [unbind bindings]
    (unbind)))

(defn init
  "
  Initializes our key bindings by binding the global keys
  Creates a list of unbind functions for global keys
  Returns a cleanup function to unbind all global key bindings
  "
  [config]
  (let [keys (or config.keys [])
        bindings (bind-global-keys keys)]
    (fn cleanup
      []
      (unbind-global-keys bindings))))

{:init       init
 :action->fn action->fn
 :bind-keys  bind-keys
 :do-action  do-action}
