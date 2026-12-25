(require-macros :lib.clojure)
(ns lib.testing
  (:require [lib.core :refer [atom deref reset! swap! conj assoc update update-in inc]]))

(def initial-state {:suite nil
                    :before []
                    :after []
                    :ran 0
                    :failed 0
                    :passed 0})

(def suites (atom []))
;; :suite is the index of the suite being collected
(def state (atom initial-state))

;; 4-bit colors
;; https://i.stack.imgur.com/9UVnC.png

(def colors {:red   "31"
             :green "92"})

(defn describe
  [suite-name suite-f]
  (swap! suites conj {:name suite-name
                      :suite suite-f
                      :before []
                      :after []
                      :tests []}))

(defn it
  [description test-f]
  (if-let [i (. (deref state) :suite)]
    (swap! suites update-in [i :tests] conj {:desc description
                                              :test test-f})
    (error "Calling it outside of a describe test suite")))

(defn add-hook
  "Adds F to the KEY (:before or :after) hooks of the current suite, or the
  global ones outside of a suite."
  [key f]
  (if-let [i (. (deref state) :suite)]
    (swap! suites update-in [i key] conj f)
    (swap! state update key conj f)))

(defn before
  [before-f]
  (add-hook :before before-f))

(defn after
  [after-f]
  (add-hook :after after-f))

(defn collect-tests
  []
  ;; Re-reads suites each step, as suites may describe more suites.
  (loop [i 1]
    (when-let [suite-map (. (deref suites) i)]
      (swap! state assoc :suite i)
      (suite-map.suite)
      (recur (+ i 1))))
  (deref suites))

(defn run-live
  "Calls F on each item of the list (GET) gives and its index, reading the
  list again at every step, so items registered while running are run too."
  [get f]
  (loop [i 1]
    (when-let [x (. (or (get) []) i)]
      (f x i)
      (recur (+ i 1)))))

(defn color
  [text color]
  (assert (. colors color) (.. "Color " color " could not be found"))
  (.. "\27[" (. colors color) "m" text "\27[0m"))


(defn green
  [text]
  (color text :green))

(defn red
  [text]
  (color text :red))

(defn try-test
  [f]
  (let [(ok err) (xpcall f (fn [err]
                             (swap! state update :failed inc)
                             (print (.. "    " (red "[ FAIL ]") "\n"))
                             (print (debug.traceback err) "\n")))]
    (when ok
      (print  (.. "    " (green "[ OK ]") "\n"))
      (swap! state update :passed inc))))

(defn init
  []
  (reset! suites [])
  (reset! state initial-state))

(defn run-all-tests
  []
  (print "")
  (let [start (os.clock)]
    (run-live #(. (deref state) :before) #($1))
    (run-live #(deref suites)
              (fn [suite-map i]
                (let [live #(. (deref suites) i $1)]
                  (print suite-map.name "\n")
                  (run-live #(live :before) #($1))
                  (run-live #(live :tests)
                            (fn [test-map]
                              (print (.. "  " test-map.desc " ...  \t"))
                              (try-test test-map.test)
                              (swap! state update :ran inc)))
                  (run-live #(live :after) #($1)))))
    (run-live #(. (deref state) :after) #($1))
    (let [end (os.clock)
          elapsed (- end start)
          {: ran : passed : failed} (deref state)]
      (print (.. "\n  Ran " ran " tests " (green passed) " passed " (red failed) " failed in " elapsed " seconds"))
      (when (> failed 0)
        (error "Tests failed")))))

{: init
 ;; A view, so holders of it see suites registered later.
 :suites (setmetatable {} {:__index #(. (deref suites) $2)
                           :__len #(length (deref suites))})
 : after
 : before
 : it
 : describe
 : collect-tests
 : run-all-tests}
