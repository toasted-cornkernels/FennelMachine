(require-macros :lib.clojure)
(local {: atom
        : deref
        : reset!
        : swap!
        : conj
        : assoc
        : update
        : update-in
        : inc} (require :lib.core))

(local initial-state {:suite nil
                      :before []
                      :after []
                      :ran 0
                      :failed 0
                      :passed 0})

(local suites (atom []))
;; :suite is the index of the suite being collected
(local state (atom initial-state))

;; 4-bit colors
;; https://i.stack.imgur.com/9UVnC.png

(local colors {:red :31 :green :92})

(fn describe [suite-name suite-f]
  (swap! suites conj {:name suite-name
                      :suite suite-f
                      :before []
                      :after []
                      :tests []}))

(fn it [description test-f]
  (if-let [i (. (deref state) :suite)]
          (swap! suites update-in [i :tests] conj
                 {:desc description :test test-f})
          (error "Calling it outside of a describe test suite")))

(fn add-hook [key f]
  "Adds F to the KEY (:before or :after) hooks of the current suite, or the
  global ones outside of a suite."
  (if-let [i (. (deref state) :suite)] (swap! suites update-in [i key] conj f)
          (swap! state update key conj f)))

(fn before [before-f]
  (add-hook :before before-f))

(fn after [after-f]
  (add-hook :after after-f))

(fn collect-tests []
  ;; Re-reads suites each step, as suites may describe more suites.
  (loop [i 1] (when-let [suite-map (. (deref suites) i)]
                        (swap! state assoc :suite i) (suite-map.suite)
                        (recur (+ i 1))))
  (deref suites))

(fn run-live [get f]
  "Calls F on each item of the list (GET) gives and its index, reading the
  list again at every step, so items registered while running are run too."
  (loop [i 1] (when-let [x (. (or (get) []) i)] (f x i) (recur (+ i 1)))))

(fn color [text color]
  (assert (. colors color) (.. "Color " color " could not be found"))
  (.. "\027[" (. colors color) :m text "\027[0m"))

(fn green [text]
  (color text :green))

(fn red [text]
  (color text :red))

(fn try-test [f]
  (let [(ok err) (xpcall f
                         (fn [err]
                           (swap! state update :failed inc)
                           (print (.. "    " (red "[ FAIL ]") "\n"))
                           (print (debug.traceback err) "\n")))]
    (when ok
      (print (.. "    " (green "[ OK ]") "\n"))
      (swap! state update :passed inc))))

(fn init []
  (reset! suites [])
  (reset! state initial-state))

(fn run-all-tests []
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
      (print (.. "\n  Ran " ran " tests " (green passed) " passed "
                 (red failed) " failed in " elapsed " seconds"))
      (when (> failed 0)
        (error "Tests failed")))))

{: init
 ;; A view, so holders of it see suites registered later.
 :suites (setmetatable {}
                       {:__index #(. (deref suites) $2)
                        :__len #(length (deref suites))})
 : after
 : before
 : it
 : describe
 : collect-tests
 : run-all-tests}
