"
What FennelMachine knows of the world, as Datalog rules (lib/datalog.fnl) for
minor modes' :when bodies and hooks to ask about, the latter with the macros
of world-macros.fnl.

Each predicate names a state and asks the module that knows it, through a
function, only when a question reaches it:

  [:url ?app ?url]        the address Safari's focused window shows
  [:host ?app ?host]      that address's host, lowercased
  [:shows ?app ?site]     the host is ?SITE, bound by the question, or under it
  [:reader ?app]          Safari shows Reader
  [:do-not-disturb]       Do Not Disturb is on
  [:call]                 there's a call (calls.fnl)
  [:keeping-awake]        the display is kept from sleeping
  [:clipboard-paused]     clipboard history is paused
"

(local datalog (require :lib.datalog))
(local str (require :lib.string))

(fn safari [f]
  #((. (require :safari) f) $...))

(fn within? [host site]
  "Whether HOST is SITE or one of its subdomains."
  (or (= host site) (str.ends-with? host (.. "." site))))

(local rules
       [[[:url :?app :?url] [[(safari :url) :?app] :?url]]
        [[:host :?app :?host]
         [:url :?app :?url]
         [[(safari :host) :?url] :?host]]
        [[:shows :?app :?site] [:host :?app :?host] [within? :?host :?site]]
        [[:reader :?app] [(safari :reader?) :?app]]
        [[:do-not-disturb] [#((. (require :toggles) :do-not-disturb?))]]
        [[:call] [#((. (require :calls) :in-call?))]]
        [[:keeping-awake] [#(hs.caffeinate.get :displayIdle)]]
        [[:clipboard-paused] [#((. (require :clipboard) :paused?))]]])

(local theory (datalog.theory rules))

(fn holds? [question]
  "Whether the world's rules prove QUESTION, a literal such as
  [:shows app :laftel.net]."
  (datalog.holds? theory question))

(fn ask [body]
  "The ways the world's rules prove BODY, literals as in a rule's body, each a
  map from the names of their variables to values."
  (datalog.ask theory body))

{: rules : holds? : ask : within?}
