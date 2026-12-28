"
Hooks, as Emacs has them: a hook is a name, such as :laftel-mode-on-hook, that
functions are added to with `add-hook` and that whatever the hook is about runs
with `run-hooks`. Neither side knows the other: lib.modes runs a minor mode's
hooks when it turns on or off, whoever has added functions to them.

  (add-hook :call-mode-on-hook #(toggles.hold-do-not-disturb :call))

Whatever runs a hook documents it with `define-hook`, as Emacs' defvar does,
so describe-variable can list it before anything is added to it.

A function is added once; adding it again does nothing. Functions run in the
order they were added, or first if added with ?DEPTH :first, and one that
errors is logged and doesn't stop the others.
"

(require-macros :lib.clojure)
(local {: atom
        : deref
        : swap!
        : update
        : conj
        : concat
        : remove
        : includes?
        : seq
        : assoc
        : keys
        : distinct
        : sort} (require :lib.core))

(local log (hs.logger.new :hooks.fnl :info))

(local hooks (atom {}))
(local docs (atom {}))

(fn define-hook [hook doc]
  "Document HOOK with DOC, for describe-variable."
  (swap! docs assoc hook doc)
  nil)

(fn hook-doc [hook]
  "HOOK's documentation, or nil."
  (. (deref docs) hook))

(fn hook-names []
  "The hooks defined or with functions, sorted."
  (sort (distinct (concat (or (keys (deref docs)) [])
                          (or (keys (deref hooks)) [])))))

(fn hook-functions [hook]
  "The functions added to HOOK, in the order they run."
  (or (. (deref hooks) hook) []))

(fn add-hook [hook f ?depth]
  "Add F to HOOK, to run last, or first when ?DEPTH is :first. Adding a
  function already there does nothing."
  (swap! hooks update hook #(let [fs (or $1 [])]
                              (if (includes? fs f) fs
                                  (= ?depth :first) (concat [f] fs)
                                  (conj fs f))))
  nil)

(fn remove-hook [hook f]
  "Remove F from HOOK."
  (swap! hooks update hook #(remove #(= $1 f) (or $1 [])))
  nil)

(fn hooked? [hook]
  "Whether any function has been added to HOOK."
  (not= nil (seq (hook-functions hook))))

(fn run-hooks [hook ...]
  "Call each function added to HOOK with the arguments that follow, logging
  the errors of those that fail."
  (let [args (table.pack ...)]
    (doseq [f (hook-functions hook)]
           (let [(ok? err) (pcall f (table.unpack args 1 args.n))]
             (when (not ok?)
               (log.ef "%s: %s" hook err)))))
  nil)

{: add-hook
 : remove-hook
 : run-hooks
 : hook-functions
 : hooked?
 : define-hook
 : hook-doc
 : hook-names}
