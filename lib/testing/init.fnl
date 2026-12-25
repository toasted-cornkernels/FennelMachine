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
    (doseq [before-f (. (deref state) :before)]
      (before-f))
    (doseq [suite-map (deref suites)]
      (print suite-map.name "\n")
      (doseq [before-f suite-map.before]
        (before-f))
      (doseq [test-map suite-map.tests]
        (print (.. "  " test-map.desc " ...  \t"))
        (try-test test-map.test)
        (swap! state update :ran inc))
      (doseq [after-f suite-map.after]
        (after-f)))
    (doseq [after-f (. (deref state) :after)]
      (after-f))
    (let [end (os.clock)
          elapsed (- end start)
          {: ran : passed : failed} (deref state)]
      (print (.. "\n  Ran " ran " tests " (green passed) " passed " (red failed) " failed in " elapsed " seconds"))
      (when (> failed 0)
        (error "Tests failed")))))

{: init
 :suites (deref suites)
 : after
 : before
 : it
 : describe
 : collect-tests
 : run-all-tests}
