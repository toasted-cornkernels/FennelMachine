"
Helpers written in Swift, kept as source under bin/ and built on first use
with the Xcode command line tools into ~/.cache/fennelmachine, then rebuilt
whenever the source is newer than the build.
"

(require-macros :lib.clojure)
(local {: find-first
        : atom
        : deref
        : reset!
        : swap!
        : assoc
        : update
        : conj
        : concat} (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(local log (hs.logger.new :swift :info))

(fn swiftc []
  "The Swift compiler of the selected Xcode or command line tools, or nil.
  Never /usr/bin/swiftc: without the tools, that shim pops up an installer."
  (let [(dir ok) (hs.execute "/usr/bin/xcode-select -p 2>/dev/null")
        dir (and ok (str.trim dir))]
    (when (and dir (not= dir ""))
      (find-first #(hs.fs.attributes $1)
                  [(.. dir :/usr/bin/swiftc)
                   (.. dir :/Toolchains/XcodeDefault.xctoolchain/usr/bin/swiftc)]))))

(fn sdk []
  "The macOS SDK, which the compiler finds by itself only when run through
  xcrun's shims; nil if there is none."
  (let [(path ok) (hs.execute "/usr/bin/xcrun --sdk macosx --show-sdk-path 2>/dev/null")
        path (and ok (str.trim path))]
    (when (and path (not= path "")) path)))

(fn helper-path [name]
  "Where the helper NAME is built."
  (.. (os.getenv :HOME) :/.cache/fennelmachine/ name))

(fn builder [{: name : building-message : unavailable}]
  "A function (with-helper then ?quiet) that calls THEN with the path of the
  helper built from bin/NAME.swift, building it first if the source is newer.
  Without a compiler (no Xcode tools, as on a managed Mac), an earlier build
  still works; with neither, (UNAVAILABLE why ?quiet) is called instead. While
  it builds, BUILDING-MESSAGE, if any, is shown unless ?QUIET."
  (let [source (.. hs.configdir :/bin/ name :.swift)
        helper (helper-path name)
        building (atom {:task nil :waiting []})]
    (fn stale? []
      (let [built (hs.fs.attributes helper :modification)
            written (hs.fs.attributes source :modification)]
        (or (not built) (and written (< built written)))))

    (fn finish [code stderr]
      (let [{: waiting} (deref building)]
        (reset! building {:task nil :waiting []})
        (if (or (= code 0) (hs.fs.attributes helper))
            (do
              (when (not= code 0)
                (log.w name "didn't build; using the previous build:" stderr))
              (doseq [w waiting] (w.then helper)))
            (do
              (log.e name "didn't build:" stderr)
              (doseq [w waiting]
                     (unavailable "the helper didn't build; see the console"
                                  w.quiet?))))))

    (fn with-helper [then ?quiet]
      (let [compiler (and (stale?) (hs.fs.attributes source) (swiftc))]
        (if (not (stale?)) (then helper) (not compiler)
            (if (hs.fs.attributes helper) (then helper)
                (unavailable "it needs the Xcode command line tools (xcode-select --install)"
                             ?quiet))
            (do
              (swap! building update :waiting conj {: then :quiet? ?quiet})
              (when (not (. (deref building) :task))
                (when (and building-message (not ?quiet))
                  (minibuffer.message building-message))
                (hs.fs.mkdir (helper:match "(.*)/"))
                (let [sdk-args (if-let [path (sdk)] [:-sdk path] [])
                      (ok task) (pcall hs.task.new compiler #(finish $1 $3)
                                       (concat [:-O :-swift-version :5]
                                               sdk-args [:-o helper source]))]
                  (swap! building assoc :task (and ok task))
                  (when (not (and ok task (task:start)))
                    (finish -1 (tostring task)))))))
        nil))

    with-helper))

{: builder : helper-path}
