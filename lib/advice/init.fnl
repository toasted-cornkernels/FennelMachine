"
Advising API to register functions
"

(require-macros :lib.clojure)
(ns lib.advice
  (:require [fennel]
            [lib.core :refer [atom deref reset! swap! get assoc update conj vec
                              map remove comp empty? first take-last apply]]
            [lib.string :as str]))

;; Advice entries by key, each an atom of {:original f :advice [...]} that the
;; advisable function holds on to, so it keeps its advice across a reset.
(def advice (atom {}))
(def advisable (atom []))

(defn register-advisable
  [key f]
  (let [advice-entry (get (deref advice) key)]
    (when (and advice-entry
               (. (deref advice-entry) :original)
               (not (= (. (deref advice-entry) :original) f)))
        (error (.. "Advisable function " key " already exists")))
    (if advice-entry
        (swap! advice-entry assoc :original f)
        (swap! advice assoc key (atom {:original f
                                       :advice []})))
    (get (deref advice) key)))

(defn get-or-create-advice-entry
  "
  Gets or create an advice-entry without an original. This allows
  advice to be added before the advisable function is defined
  "
  [key]
  (or (get (deref advice) key)
      (do
        ;; Don't set original as that is used to determine when an
        ;; advisable function by that key was already defined
        (swap! advice assoc key (atom {:advice []}))
        (get (deref advice) key))))

(defn advisable-keys
  []
  (vec (deref advisable)))

(defn get-module-name
  []
  (let [src (. (debug.getinfo 3 "S") :short_src)
        path (->> (str.split src "/")
                  (take-last 2)
                  (str.join "/"))]
    (first (str.split path "."))))

(defn advisor
  [type f orig-f]
  (condp = type
    :override
    (fn [args]
      (f (table.unpack args)))

    :around
    (fn [args]
      (f orig-f (table.unpack args)))

    :before
    (fn [args]
      (f (table.unpack args))
      (orig-f (table.unpack args)))

    :before-while
    (fn [args]
      (and (f (table.unpack args))
           (orig-f (table.unpack args))))

    :before-until
    (fn [args]
      (or (f (table.unpack args))
          (orig-f (table.unpack args))))

    :after
    (fn [args]
      (let [ret (orig-f (table.unpack args))]
        (f (table.unpack args))
        ret))

    :after-while
    (fn [args]
      (and (orig-f (table.unpack args))
           (f (table.unpack args))))

    :after-until
    (fn [args]
      (or (orig-f (table.unpack args))
          (f (table.unpack args))))

    :filter-args
    (fn [args]
      (orig-f (table.unpack (f (table.unpack args)))))

    :filter-return
    (fn [args]
      (f (orig-f (table.unpack args))))))

(defn apply-advice
  [entry args]
  (((apply comp
           (map (fn [{: f
                      : type}]
                  (fn [next-f]
                    (advisor type f next-f)))
                entry.advice))
    (fn [...] (entry.original (table.unpack [...]))))
   args))

(defn dispatch-advice
  [entry args]
  (if (not (empty? entry.advice))
      (apply-advice entry args)
      (entry.original (table.unpack args))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public API
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn make-advisable
  "
  Registers a function name against the global advisable table that
  contains advice registered for a function. Advice can be defined
  before a function is defined making it a really safe way to extend
  behavior without exploding config options.

  It is recommended to use the `defn` or `afn` macros instead.

  Usage:
  (make-advisable :some-func (fn some-func [] \"Some return string\"))

  - Supports passing some-func directly into add-advice
  - Supports passing in some-func.key directly into add-advice
  - Supports passing in a string like :path/to/module/some-func to
    add-advice
  "
  [fn-name f]
  (let [module (get-module-name)
        key (.. module "/" fn-name)
        advice-entry (register-advisable key f)
        ret {:key key
             :advice advice-entry}]
    (setmetatable ret
                  {:__name fn-name
                   :__call (fn [_tbl ...]
                             (dispatch-advice (deref advice-entry) [...]))
                   :__index (fn [tbl key]
                              (. tbl key))})
    (doseq [[k v] (or (. fennel.metadata f) [])]
      (: fennel.metadata :set ret k v))
    ret))

(defn add-advice
  "
  Register advice for an advisable function. It is recommended to use
  the `defadvice` macro instead.

  Takes a key string or a callable table with a key property, an
  advising type key string, and an advising function

  Returns nil, as it performs a side-effect
  "
  [f advice-type advice-fn]
  (let [key (or f.key f)
        advice-entry (get-or-create-advice-entry key)]
    (when advice-entry
      (swap! advice-entry update :advice conj {:type advice-type :f advice-fn})
      nil)))

(defn remove-advice
  "
  Remove advice from a function
  "
  [f advice-type advice-fn]
  (let [key (or f.key f)
        advice-entry (get (deref advice) key)]
    (swap! advice-entry update :advice
           (partial remove #(and (= $1.type  advice-type)
                                 (= $1.f     advice-fn))))
    nil))

(defn reset
  "
  Anticipated for internal, testing, and debugging
  Use with Caution
  "
  []
  (reset! advice {})
  (reset! advisable []))

(defn print-advisable-keys
  "
  Prints a list of advisable function keys
  "
  []
  (print "\nAdvisable functions:\n")
  (doseq [key (advisable-keys)]
    (print (.. "  :" key))))

(defn get-advice
  "
  Returns the advice list for a given function or advice entry key
  "
  [f-or-key]
  (if-let [advice-entry (get (deref advice) (or f-or-key.key f-or-key))]
    (map
     (fn [adv]
       {:f (tostring adv.f) :type adv.type})
     (. (deref advice-entry) :advice))
    []))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exports
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

{: reset
 : make-advisable
 : add-advice
 : remove-advice
 : get-advice
 : print-advisable-keys}
