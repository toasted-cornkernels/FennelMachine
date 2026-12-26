(require-macros :lib.clojure)
(local fennel (require :fennel))
(local globals (require :lib.globals))
(local {: rest} (require :lib.core))

(local homedir (os.getenv "HOME"))
(local customdir (.. homedir "/.spacehammer"))
(tset fennel :path (.. customdir "/?.fnl;" fennel.path))
(tset fennel :path (.. customdir "/?/init.fnl;" fennel.path))

;; Setup some globals for test files and debugging


(global {: after
         : before
         : describe
         : it} (require :lib.testing))

;; Pull in some locals from the testing library as well

(local {: init
        : collect-tests
        : run-all-tests} (require :lib.testing))

(fn load-tests [args]
  "
  Takes a list of args starting with a directory
  Runs each test file using fennel.dofile
  "
  (init)
  (let [[dir & test-files] (rest args)]
    (doseq [test-file test-files]
      (let [test-file-path (hs.fs.pathToAbsolute (.. dir "/" test-file))]
        (print "Running tests for" test-file-path)
        (fennel.dofile test-file-path))))
  (collect-tests)
  (run-all-tests))


{: load-tests}
