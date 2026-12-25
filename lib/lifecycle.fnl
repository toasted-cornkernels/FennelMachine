"
Functions for calling lifecycle methods of config.fnl local app configuration or
lifecycle methods assigned to a specific modal menu in config.fnl.
{:key \"emacs\"
 :launch (fn [] (hs.alert \"Launched emacs\"))
 :activate (fn [] (hs.alert \"Entered emacs\"))
 :deactivate (fn [] (hs.alert \"Leave emacs\"))
 :exit (fn [] (hs.alert \"Closed emacs\"))}
Meant for internal use only.
"

(require-macros :lib.clojure)
(ns lib.lifecycle
  (:require [lib.bind :refer [do-action]]))
(def log (hs.logger.new "lifecycle.fnl" "debug"))

(defn do-method
  "
  Takes a app menu table from config.fnl
  Calls the lifecycle function if a function instance or resolves it to an
  action if an action string was provided like \"lib.lifecycle:do-method\"
  Takes a config.fnl app table and a method name string to try and call.
  Returns the return value of calling the provided lifecycle function.
  "
  [obj method-name]
  (let [method (. obj method-name)]
    (match (type method)
      :function (method obj)
      :string (do-action method [obj])
      _       (log.wf "Could not call lifecycle method %s on %s"
                      method-name
                      obj))))

(defn call-method
  "Calls lifecycle METHOD-NAME on MENU when MENU defines it."
  [menu method-name]
  (when (and menu (. menu method-name))
    (do-method menu method-name)))

(defn activate-app
  "Calls :activate method on an app in config.fnl when focused on by user"
  [menu]
  (call-method menu :activate))

(defn close-app
  "Calls the :close method on an app in config.fnl when closed by the user"
  [menu]
  (call-method menu :close))

(defn deactivate-app
  "Calls the :deactivate method on a config.fnl app when user blurs the app"
  [menu]
  (call-method menu :deactivate))

(defn enter-menu
  "Calls the :enter lifecycle method on a modal menu table in config.fnl"
  [menu]
  (call-method menu :enter))

(defn exit-menu
  "Calls the :exit lifecycle method on a modal menu table defined in config.fnl"
  [menu]
  (call-method menu :exit))

(defn launch-app
  "Calls the :launch app table in config.fnl when user opens the app."
  [menu]
  (call-method menu :launch))

{:activate-app   activate-app
 :close-app      close-app
 :deactivate-app deactivate-app
 :enter-menu     enter-menu
 :exit-menu      exit-menu
 :launch-app     launch-app}
