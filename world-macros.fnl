;; Macros for asking world.fnl in the Datalog of lib/datalog.fnl from Fennel,
;; for hooks:
;;
;;   (require-macros :world-macros)
;;
;;   (when-holds [[:shows app :laftel.net]] (reload app))
;;   (doq [[:mic-call-by ?app]] (log.i "on a call in" ?app))
;;
;; A query is a rule's body, a vector of literals. In it, a symbol starting
;; with ? is a variable, bound as a local of that name in the forms that
;; follow, and _ is any value; anything else, such as app above, is a Fennel
;; expression whose value is a constant.

(fn variable? [form]
  (and (sym? form) (not= nil (: (tostring form) :match "^%?."))))

(fn convert [form]
  "FORM, a query, with its variables made strings."
  (if (variable? form) (tostring form)
      (and (sym? form) (= (tostring form) "_")) "_"
      (sequence? form) (sequence (table.unpack (icollect [_ x (ipairs form)]
                                                 (convert x))))
      form))

(fn variables [form]
  "The names of FORM's variables, each once, in order."
  (let [names []]
    (fn walk [x]
      (if (variable? x)
          (when (not (accumulate [seen false _ n (ipairs names) &until seen]
                       (= n (tostring x))))
            (table.insert names (tostring x)))
          (sequence? x)
          (each [_ y (ipairs x)] (walk y))))

    (walk form)
    names))

(fn bindings [query answer]
  (let [out []]
    (each [_ name (ipairs (variables query))]
      (table.insert out (sym name))
      (table.insert out `(. ,answer ,name)))
    out))

(fn ask [query]
  `((. (require :world) :ask) ,(convert query)))

(fn if-holds [query then else]
  "Evaluate THEN with QUERY's variables bound to its first answer, or ELSE if
  world.fnl's rules prove no answer."
  (let [answer (gensym :answer)]
    `(let [,answer (. ,(ask query) 1)]
       (if ,answer
           (let ,(bindings query answer) ,then)
           ,else))))

(fn when-holds [query ...]
  "Evaluate the forms with QUERY's variables bound to its first answer, if
  world.fnl's rules prove one."
  (let [answer (gensym :answer)]
    `(let [,answer (. ,(ask query) 1)]
       (when ,answer
         (let ,(bindings query answer) ,...)))))

(fn doq [query ...]
  "Evaluate the forms once for each answer to QUERY, with its variables bound,
  for their effects; nil."
  (let [answer (gensym :answer)]
    `(do
       (each [_# ,answer (ipairs ,(ask query))]
         (let ,(bindings query answer) ,...))
       nil)))

{: if-holds : when-holds : doq}
