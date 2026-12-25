(require-macros :lib.clojure)
(ns lib.testing.test-runner
  (:require [fennel]
            lib.globals
            [lib.core :refer [rest]]))

(def homedir (os.getenv "HOME"))
(def customdir (.. homedir "/.spacehammer"))
(tset fennel :path (.. customdir "/?.fnl;" fennel.path))
(tset fennel :path (.. customdir "/?/init.fnl;" fennel.path))

;; Setup some globals for test files and debugging


(global {: after
         : before
         : describe
         : it} (require :lib.testing))

;; Pull in some locals from the testing library as well

(def {: init
      : collect-tests
      : run-all-tests} (require :lib.testing))

(defn load-tests
  "
  Takes a list of args starting with a directory
  Runs each test file using fennel.dofile
  "
  [args]
  (init)
  (let [[dir & test-files] (rest args)]
    (doseq [test-file test-files]
      (let [test-file-path (hs.fs.pathToAbsolute (.. dir "/" test-file))]
        (print "Running tests for" test-file-path)
        (fennel.dofile test-file-path))))
  (collect-tests)
  (run-all-tests))


{: load-tests}
