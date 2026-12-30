# FennelMachine: guide for contributors and agents

FennelMachine is a Hammerspoon config written in Fennel (Lua 5.4). See
`README.org` for what it does and how the leader keys are laid out, and
`DESIGN.org` for how the code is put together.

## Code style: functional, close to Clojure

**All new code must be written in a functional, Clojure-like style, and
existing code must stay that way.** When you touch a module, leave it at least
as functional as you found it. Don't reintroduce `var`/`set`-based state or
hand-rolled accumulation loops.

**Fennel's own forms come first.** Where Fennel has a direct equivalent of a
Clojure form, use Fennel's: `fn`/`lambda` (not `defn`), `local` (not `def`),
`(local x (require :x))` (not `ns`), a multi-branch `if` (not `cond`),
`-?>`/`-?>>` (not `some->`), `for` (not `dotimes`), `(when (not …))` (not
`when-not`), and `{: a : b &as m}` destructuring (not `{:keys [a b]}`). Don't
add macros that only rename a Fennel form.

The building blocks:

- `lib/clojure.fnl`: the Clojure macros Fennel has no equivalent of. Use
  `(require-macros :lib.clojure)` only in modules that use them:
  `if-let`/`when-let`, `if-some`/`when-some`, `when-first`, `condp`,
  `cond->`/`cond->>`, `as->`, `doseq`, `forv` (Clojure's `for`, eager),
  `loop`/`recur`, `into` and `defmulti`/`defmethod`.
- `lib/core.fnl`: `clojure.core` functions. They take the collection last,
  don't mutate, and are eager. Examples: `map`, `filter`, `keep`, `reduce`,
  `reduce-kv`, `assoc`, `update-in`, `merge`, `group-by`, `some`, `find-first`,
  `atom`/`swap!`/`reset!`, and the transients `assoc!`/`conj!`.
- `lib/string.fnl`: `clojure.string` (`str.join`, `str.split`, `str.trim`,
  `str.starts-with?`, …). It matches plain strings unless you pass
  `{:pattern true}`.
- `test/core-test.fnl` has usage examples. `lib/menu-extras.fnl` is a small,
  typical module to imitate.

### Module shape

```fennel
"Module docstring."

(require-macros :lib.clojure)          ; only if the module uses its macros
(local {: map : filter : assoc : atom} (require :lib.core))
(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(local max-items 10)
(local state (atom {:shown nil}))       ; module state lives in atoms

(fn frame-of [win]
  "Docstring after the argument vector, as Fennel has it."
  (: win :frame))

{: frame-of}                            ; the exports table stays last
```

### Rules

1. **Definitions.** Top-level functions are `(fn name [args] "doc" …)` and
   values are `local`. Every public function gets a docstring, because
   `describe.fnl` and the help commands show docstrings to the user. A forward
   reference is `(var name nil)`, later `(set name (fn […] …))`. A recursive
   local helper is a `(fn name […] …)` statement inside the body.
2. **State.** Module state lives in atoms, changed with `swap!`/`reset!` and
   read with `deref`. Group related state into one atom holding a map. No
   module-level `var` except for forward references. Callbacks passed to
   `swap!` must be pure: `swap!` passes the current value itself, not a copy.
3. **Data.** Treat tables you don't own, and state values, as immutable. Use
   `assoc`/`update`/`merge`/`dissoc` to get new tables. Building a fresh local
   table with `assoc!`/`conj!` (or `tset`) before returning it is fine.
4. **Iteration.** Use `map`/`filter`/`keep`/`mapcat`/`reduce`/`forv`/`into` to
   build values, and `doseq` or `for` for side effects. Use `some` or
   `find-first` to search, not `accumulate … &until`. Avoid `var` accumulators
   inside functions; use `reduce` or `loop`/`recur` instead.
5. **Control flow.** Use a multi-branch `if` when there are two or more tests,
   `when-let`/`if-let` for nil guards, `-?>` for nil-safe chains, and
   `(if (not …))`/`(when (not …))` for negated tests.
6. **Interop is imperative, like Java interop in Clojure.** Hammerspoon objects
   (canvases, timers, eventtaps, AX elements, `(: obj :method …)`) are used
   directly. Keep the imperative parts at the edges and the logic in pure
   functions.
7. **Commands return `nil`.** Functions bound to keys or `"module:fn"` actions
   are called for their effects. End them with `nil` rather than leaking an
   atom or a table.

### Gotchas

- `nth`, `subvec` and `index-of` are **0-based** like Clojure. `(. v i)`,
  `for` and Lua APIs stay 1-based.
- `seq`/`items` treat any table with key `1` as a vector. For maps keyed by
  numbers, use `keys`/`vals`/`reduce-kv`.
- Calling `map` on a map yields `[k v]` entries, as in Clojure.
- `-?>` stops at `false` as well as `nil`.
- Fennel operators (`+`, `=`, `..`, `not`, …) aren't first-class values. Wrap
  them, e.g. `#(+ $1 $2)`.
- `into` is both a `lib.clojure` macro and a `lib.core` function; with the
  macros required, `(into …)` is the macro.
- Lua allows at most 200 locals per function, and a module's main chunk counts
  as one function. `hints.fnl` is at the limit, so large modules use
  `(local c (require :lib.core))` and call `c.map` etc.
- **Performance.** `hints.fnl`, window ordering, minibuffer filtering and
  anything that walks the accessibility tree run under time budgets.
  - Don't copy collections repeatedly inside hot loops; use transients.
  - Don't create closures per element: with metadata on, each `(fn …)` pays
    a metadata cost every time it's created (`#(…)` doesn't). Build helpers
    once at load, `(local f (let [helper …] (fn f […] …)))`, or use `#(…)`.
  - Fennel's `icollect`/`accumulate` are acceptable in measured hot paths only.

- **Canvases, timers and taps.** Delete canvases with `lib.canvas`'s `release`,
  not `canvas:delete`, so their windows are freed. A timer or eventtap keeps
  its callback until the timer itself is collected, so a callback that closes
  over the table holding that timer keeps the table alive forever, even after
  `stop`. When you dispose of such a table, stop its timers and drop them from
  it.

## Formatting

All final code must be formatted with `fnlfmt` (`fnlfmt --fix FILE`, or
`M-x fennel-format` in Emacs). Run it on every `.fnl` file you add or change
before committing, and don't hand-adjust its layout afterwards.

- `fnlfmt` isn't idempotent: run `--fix` again until `fnlfmt --check FILE` is
  quiet.
- The one exception is number literals. `fnlfmt` rewrites hex to decimal
  (`0x0300` → `768`) and floats to integers (`1.0` → `1`, `1e9` →
  `1000000000`), which loses meaning and changes the Lua number type. Restore
  those as written. Rewrites that keep the type, such as `.5` → `0.5`, are
  fine.
- Because of those restored literals, `--check` reports these files as "Not
  formatted", and that's expected. If a literal is the only difference
  between a file and `fnlfmt FILE`, the file counts as formatted.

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
