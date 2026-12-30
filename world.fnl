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
  [:title ?app ?title]    the title of ?APP's focused window
  [:frontmost ?app]       ?APP, bound by the question, is the frontmost app
  [:private ?app]         ?APP's focused window is a private browsing window
  [:language ?app ?lang]  ?APP's focused window is in Korean (:ko) or Japanese
                          (:ja), going by its title's script, or else by the
                          address's country domain
  [:slideshow ?app]       Preview plays a slideshow
  [:do-not-disturb]       Do Not Disturb is on
  [:call]                 there's a call (calls.fnl)
  [:keeping-awake]        the display is kept from sleeping
  [:clipboard-paused]     clipboard history is paused

and facts, of this Mac and its user:

  [:vpn-site ?site ?region]   ?SITE needs a VPN exiting in ?REGION, a country
                              code as Cloudflare's trace gives it
  [:input-source ?lang ?id]   the input source to type ?LANG with
"

(local datalog (require :lib.datalog))
(local {: reduce : update : inc : concat} (require :lib.core))
(local str (require :lib.string))

(fn safari [f]
  #((. (require :safari) f) $...))

(fn within? [host site]
  "Whether HOST is SITE or one of its subdomains."
  (or (= host site) (str.ends-with? host (.. "." site))))

(fn title [app]
  (-?> (: app :focusedWindow) (: :title)))

(fn frontmost? [app]
  (= (-?> (hs.application.frontmostApplication) (: :pid)) (: app :pid)))

(fn private-title? [text]
  "Whether TEXT is a private browsing window's title, which Safari and Firefox
  end with Private Browsing."
  (str.ends-with? text "Private Browsing"))

(fn script-counts [text]
  "How many of TEXT's characters are Hangul and how many kana; none if it
  isn't valid UTF-8."
  (let [[ok? & codes] [(pcall utf8.codepoint text 1 -1)]]
    (reduce (fn [counts c]
              (if (or (<= 0xAC00 c 0xD7A3) (<= 0x1100 c 0x11FF) (<= 0x3130 c 0x318F))
                  (update counts :ko inc)
                  (<= 0x3040 c 0x30FF)
                  (update counts :ja inc)
                  counts)) {:ko 0 :ja 0} (if ok? codes []))))

(fn title-language [text]
  "The language TEXT is written in, :ko or :ja, if it has at least two Hangul
  or kana characters, and more of one than of the other. Kanji alone could be
  Chinese, so they don't count."
  (let [{: ko : ja} (script-counts text)]
    (if (and (>= ko 2) (> ko ja)) :ko
        (and (>= ja 2) (> ja ko)) :ja)))

(fn host-language [host]
  "The language of HOST's country domain, :ko or :ja, if it's Korea's or
  Japan's."
  (if (str.ends-with? host :.kr) :ko
      (str.ends-with? host :.jp) :ja))

(fn slideshow? [app]
  ((. (require :preview) :slideshow?) app))

(local facts
       [[[:vpn-site :laftel.net :KR]]
        [[:input-source :ko :com.apple.inputmethod.Korean.2SetKorean]]
        [[:input-source :ja :net.mtgto.inputmethod.macSKK.hiragana]]])

(local rules (concat [[[:url :?app :?url] [[(safari :url) :?app] :?url]]
                      [[:host :?app :?host]
                       [:url :?app :?url]
                       [[(safari :host) :?url] :?host]]
                      [[:shows :?app :?site]
                       [:host :?app :?host]
                       [within? :?host :?site]]
                      [[:reader :?app] [(safari :reader?) :?app]]
                      [[:title :?app :?title] [[title :?app] :?title]]
                      [[:frontmost :?app] [frontmost? :?app]]
                      [[:private :?app]
                       [:title :?app :?title]
                       [private-title? :?title]]
                      [[:language :?app :?lang]
                       [:title :?app :?title]
                       [[title-language :?title] :?lang]]
                      [[:language :?app :?lang]
                       [:host :?app :?host]
                       [[host-language :?host] :?lang]]
                      [[:slideshow :?app] [slideshow? :?app]]
                      [[:do-not-disturb]
                       [#((. (require :toggles) :do-not-disturb?))]]
                      [[:call] [#((. (require :calls) :in-call?))]]
                      [[:keeping-awake] [#(hs.caffeinate.get :displayIdle)]]
                      [[:clipboard-paused]
                       [#((. (require :clipboard) :paused?))]]]
                     facts))

(local theory (datalog.theory rules))

(fn holds? [question]
  "Whether the world's rules prove QUESTION, a literal such as
  [:shows app :laftel.net]."
  (datalog.holds? theory question))

(fn ask [body]
  "The ways the world's rules prove BODY, literals as in a rule's body, each a
  map from the names of their variables to values."
  (datalog.ask theory body))

{: rules : holds? : ask : within? : title-language : host-language}
