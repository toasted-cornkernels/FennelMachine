# FennelMachine: guide for contributors and agents

FennelMachine is a Hammerspoon config written in Fennel (Lua 5.3). See
`README.org` for what it does and how the leader keys are laid out.

## Code style: functional, close to Clojure

**All new code must be written in a functional, Clojure-like style, and
existing code must stay that way.** When you touch a module, leave it at least
as functional as you found it. Don't reintroduce `var`/`set`-based state or
hand-rolled accumulation loops.

The building blocks:

- `lib/clojure.fnl`: macros. Use `(require-macros :lib.clojure)`. They provide
  `ns`, `def`, `defn`, `defn-`, `defonce`, `declare`, `letfn`,
  `defmulti`/`defmethod`, `if-let`/`when-let`, `if-some`/`when-some`,
  `when-first`, `if-not`/`when-not`, `cond` (with `:else`), `condp`,
  `some->`/`some->>`, `cond->`/`cond->>`, `as->`, `doseq`, `forv` (Clojure's
  `for`, eager), `dotimes`, `loop`/`recur` and `into`.
- `lib/core.fnl`: `clojure.core` functions. They take the collection last,
  don't mutate, and are eager. Examples: `map`, `filter`, `keep`, `reduce`,
  `reduce-kv`, `assoc`, `update-in`, `merge`, `group-by`, `some`, `find-first`,
  `atom`/`swap!`/`reset!`, and the transients `assoc!`/`conj!`.
- `lib/string.fnl`: `clojure.string` (`str/join`, `str/split`, `str/trim`,
  `str/starts-with?`, …). It matches plain strings unless you pass
  `{:pattern true}`.
- `test/core-test.fnl` has usage examples. `lib/menu-extras.fnl` is a small,
  typical module to imitate.

### Module shape

```fennel
"Module docstring."

(require-macros :lib.clojure)
(ns windows
  (:require [lib.core :refer [map filter assoc]]
            [lib.string :as str]
            [lib.minibuffer :as minibuffer]))

(def max-items 10)
(defonce state (atom {:shown nil}))   ; module state lives in atoms

(defn frame-of
  "Docstring before the argument vector, as in Clojure."
  [win]
  (: win :frame))

{: frame-of}                          ; the exports table stays last
```

### Rules

1. **Definitions.** Use `defn`/`def`/`defonce`, not top-level
   `fn`/`local`/`var`. Every public function gets a docstring, because
   `describe.fnl` and the help commands show docstrings to the user. Use
   `declare` for forward references.
2. **State.** Module state lives in atoms, changed with `swap!`/`reset!` and
   read with `deref`. Group related state into one atom holding a map. No
   module-level `var`. Callbacks passed to `swap!` must be pure: `swap!` passes
   the current value itself, not a copy.
3. **Data.** Treat tables you don't own, and state values, as immutable. Use
   `assoc`/`update`/`merge`/`dissoc` to get new tables. Building a fresh local
   table with `assoc!`/`conj!` (or `tset`) before returning it is fine.
4. **Iteration.** Use `map`/`filter`/`keep`/`mapcat`/`reduce`/`forv`/`into` to
   build values, and `doseq`/`dotimes` for side effects. Use `some` or
   `find-first` to search, not `accumulate … &until`. Avoid `var` accumulators
   inside functions; use `reduce` or `loop`/`recur` instead.
5. **Control flow.** Use `cond … :else` when there are two or more tests,
   `when-let`/`if-let` for nil guards, `some->` for nil-safe chains, and
   `if-not`/`when-not` for negated tests.
6. **Interop is imperative, like Java interop in Clojure.** Hammerspoon objects
   (canvases, timers, eventtaps, AX elements, `(: obj :method …)`) are used
   directly. Keep the imperative parts at the edges and the logic in pure
   functions.
7. **Commands return `nil`.** Functions bound to keys or `"module:fn"` actions
   are called for their effects. End them with `nil` rather than leaking an
   atom or a table.

### Gotchas

- `nth`, `subvec` and `index-of` are **0-based** like Clojure. `(. v i)` and
  Lua APIs stay 1-based.
- `seq`/`items` treat any table with key `1` as a vector. For maps keyed by
  numbers, use `keys`/`vals`/`reduce-kv`.
- Calling `map` on a map yields `[k v]` entries, as in Clojure.
- Fennel operators (`+`, `=`, `..`, `not`, …) aren't first-class values. Wrap
  them, e.g. `#(+ $1 $2)`.
- `partial`, `case`, `match`, `->`, `->>`, `doto`, `when`, `let` and `fn` are
  Fennel's own. Don't define names that shadow them.
- Lua allows at most 200 locals per function, and a module's main chunk counts
  as one function. `hints.fnl` is at the limit, so large modules use
  `(:require [lib.core :as c])` and call `c.map` etc.
- **Performance.** `hints.fnl`, window ordering, minibuffer filtering and
  anything that walks the accessibility tree run under time budgets.
  - Don't copy collections repeatedly inside hot loops; use transients.
  - Don't create named closures per element: with metadata on, each `(fn name …)`
    pays a metadata cost every time it's created. Build helpers once at load,
    `(def f (let [helper …] (fn f […] …)))`, or use `#(…)`.
  - Fennel's `icollect`/`accumulate` are acceptable in measured hot paths only.

## Verifying changes

- Strict compile check for each changed file:

  ```sh
  fennel --add-macro-path "./?.fnl" \
    --globals hs,spoon,fennel,resources,get-config,describe,it,_G,utf8,alert,before,pprint \
    --compile FILE > /dev/null
  ```

- Tests: `./run-test test/*-test.fnl`. IPC is flaky, so retry until the output
  contains "Ran …".
- Reload Hammerspoon with `hs -c 'hs.reload()'` and check the console for
  errors.
- Keep public exports, `"module:fn"` action names, hotkeys and user-visible
  strings stable unless the change is about them.
