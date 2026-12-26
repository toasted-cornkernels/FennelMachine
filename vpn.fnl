"
Proton VPN, connected on demand by minor-mode hooks.

Holders such as a site's minor mode call `hold` and `release` with their name.
The VPN connects when the first holder arrives, unless it is already
connected, and disconnects once no holder remains for `linger` seconds, but
only if this module connected it. Connections use macOS' network service for
the Proton VPN app (`scutil --nc`), which goes through the server last
selected in the app. The app must be running for traffic to flow, so it is
started hidden first. `scutil` reports Connected before traffic flows, so a
connection counts as ready once the exit address changes.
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
(local tunnel-wait 20)
(local trace-url "https://1.1.1.1/cdn-cgi/trace")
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

(fn exit-ip [callback]
  "Call CALLBACK with the address the internet sees, or nil. Connection: close
  keeps the check from reusing a connection made before the tunnel."
  (hs.http.asyncGet trace-url {:Connection :close}
                    (fn [code body _]
                      (callback (and (= code 200)
                                     (string.match (or body "") "ip=([^\n]+)")))
                      nil)))

(fn wait-for-tunnel [before on-ready on-timeout]
  "Call ON-READY with the new exit address once it differs from BEFORE, which
  is when traffic flows through the tunnel, or ON-TIMEOUT after `tunnel-wait`."
  (let [started (hs.timer.secondsSinceEpoch)]
    (fn poll []
      (exit-ip (fn [ip]
                 (if (and ip (not= ip before)) (on-ready ip)
                     (> (- (hs.timer.secondsSinceEpoch) started) tunnel-wait) (on-timeout)
                     (hs.timer.doAfter 1 poll)))))

    (poll)))

(fn notify-holders []
  "Call the :on-ready callbacks of the current holders."
  (doseq [[_ on-ready] (. (deref state) :holders)]
         (when (= :function (type on-ready))
           (let [(ok err) (pcall on-ready)]
             (when (not ok) (log.ef "on-ready failed: %s" err))))))

(fn start-tunnel [before]
  "Start the service, then tell the holders once traffic no longer leaves
  from BEFORE."
  (scutil [:start service]
          (fn [code _ err]
            (if (not= code 0)
                (message (.. "couldn't connect: " err))
                (wait-for-tunnel before
                                 (fn [ip]
                                   (message (.. "connected as " ip))
                                   (notify-holders))
                                 #(message "connected, but no traffic goes through it"))))))

(fn connect [holder]
  (status (fn [current]
            (if (= current :Connected)
                (log.i "already connected; leaving the connection alone")
                (do
                  (message (.. "connecting for " holder "…"))
                  (hs.settings.set owned-key true)
                  (exit-ip (fn [before]
                             (when-app-running #(start-tunnel before))))))))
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

(fn hold [holder ?on-ready]
  "Keep the VPN connected on behalf of HOLDER, connecting it if needed. When
  this connects it, ?ON-READY is called once traffic flows through the tunnel,
  e.g. to reload a page that loaded before."
  (cancel-timer)
  (let [first? (empty? (. (deref state) :holders))]
    (swap! state update :holders assoc holder (or ?on-ready true))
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
