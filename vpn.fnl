"
Proton VPN, connected on demand by minor-mode hooks.

Holders such as a site's minor mode call `hold` and `release` with their name.
The VPN connects when the first holder arrives, unless it is already
connected, and disconnects once no holder remains for `linger` seconds, but
only if this module connected it. Connections use macOS' network service for
the Proton VPN app (`scutil --nc`), which goes through the server last
selected in the app. The app must be running for traffic to flow, so it is
started hidden first.
"

(require-macros :lib.clojure)
(local {: atom
        : deref
        : swap!
        : assoc
        : dissoc
        : update
        : concat
        : empty?
        : keys} (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))

(local log (hs.logger.new :vpn.fnl :info))

(local service :ProtonVPN)
(local bundle-id :ch.protonvpn.mac)
(local linger 30)
(local app-wait 30)
(local owned-key :vpn.owned)

;; :holders maps holder names to true; :timer is the pending disconnection.
(local state (atom {:holders {} :timer nil}))

(fn message [text]
  (minibuffer.message (.. "VPN: " text)))

(fn scutil [args callback]
  (: (hs.task.new :/usr/sbin/scutil (fn [code out err]
                                      (when callback
                                        (callback code (or out "") (or err "")))
                                      nil)
                  (concat [:--nc] args)) :start))

(fn status [callback]
  "Call CALLBACK with the service's status, e.g. Connected or Disconnected."
  (scutil [:status service]
          (fn [_ out _]
            (callback (str.trim (or (string.match out "^[^\n]*") ""))))))

(fn owned? []
  "Whether this module connected the VPN; kept across reloads."
  (= true (hs.settings.get owned-key)))

(fn when-app-running [f]
  "Start the Proton VPN app hidden if it isn't running, then call F once it is."
  (if (hs.application.get bundle-id)
      (f)
      (let [started (hs.timer.secondsSinceEpoch)]
        (: (hs.task.new :/usr/bin/open nil [:-g :-b bundle-id]) :start)
        (hs.timer.waitUntil #(or (hs.application.get bundle-id)
                                 (> (- (hs.timer.secondsSinceEpoch) started)
                                    app-wait))
                            ;; The app needs a moment to set up its tunnel.
                            #(hs.timer.doAfter 3 f) 0.5))))

(fn connect [holder]
  (status (fn [current]
            (if (= current :Connected)
                (log.i "already connected; leaving the connection alone")
                (do
                  (message (.. "connecting for " holder "…"))
                  (hs.settings.set owned-key true)
                  (when-app-running #(scutil [:start service]
                                             (fn [code _ err]
                                               (if (= code 0)
                                                   (message :connected)
                                                   (message (.. "couldn't connect: "
                                                                err))))))))))
  nil)

(fn disconnect []
  (when (owned?)
    (hs.settings.set owned-key nil)
    (message :disconnecting)
    (scutil [:stop service]))
  nil)

(fn cancel-timer []
  (when-let [timer (. (deref state) :timer)] (: timer :stop)
            (swap! state assoc :timer nil)))

(fn hold [holder]
  "Keep the VPN connected on behalf of HOLDER, connecting it if needed."
  (cancel-timer)
  (let [first? (empty? (. (deref state) :holders))]
    (swap! state update :holders assoc holder true)
    (when first? (connect holder)))
  nil)

(fn release [holder]
  "Drop HOLDER's claim; disconnect after a grace period once none remain."
  (swap! state update :holders dissoc holder)
  (when (and (empty? (. (deref state) :holders)) (owned?)
             (not (. (deref state) :timer)))
    (swap! state assoc :timer
           (hs.timer.doAfter linger
                             (fn []
                               (swap! state assoc :timer nil)
                               (when (empty? (. (deref state) :holders))
                                 (disconnect))))))
  nil)

(fn holders []
  "The names of the current holders."
  (keys (. (deref state) :holders)))

{: hold : release : holders : status : owned?}
