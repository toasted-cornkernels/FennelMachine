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

A holder can name the region, the country the traffic should leave from, as a
code such as KR. Which server Proton VPN connects to is chosen in its app, so
the region is only checked, once traffic flows, and a holder whose region the
exit isn't in is told to choose another server there.
"

(require-macros :lib.clojure)
(local {: concat : atom : deref : reset!} (require :lib.core))

(local str (require :lib.string))
(local minibuffer (require :lib.minibuffer))
(local holders (require :lib.holders))

(local log (hs.logger.new :vpn.fnl :info))

(local service :ProtonVPN)
(local bundle-id :ch.protonvpn.mac)
(local linger 30)
(local app-wait 30)
(local tunnel-wait 20)
(local trace-url "https://1.1.1.1/cdn-cgi/trace")
(local owned-key :vpn.owned)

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
  "Call CALLBACK with the address the internet sees and the country it's in,
  or nil. Connection: close keeps the check from reusing a connection made
  before the tunnel."
  (hs.http.asyncGet trace-url {:Connection :close}
                    (fn [code body _]
                      (if (= code 200)
                          (let [field #(string.match body (.. $1 "=([^\n]+)"))]
                            (callback (field :ip) (field :loc)))
                          (callback nil nil))
                      nil)))

(fn wait-for-tunnel [before on-ready on-timeout]
  "Call ON-READY with the new exit address once it differs from BEFORE, which
  is when traffic flows through the tunnel, or ON-TIMEOUT after `tunnel-wait`."
  (let [started (hs.timer.secondsSinceEpoch)]
    (fn poll []
      (exit-ip (fn [ip loc]
                 (if (and ip (not= ip before)) (on-ready ip loc)
                     (> (- (hs.timer.secondsSinceEpoch) started) tunnel-wait) (on-timeout)
                     (hs.timer.doAfter 1 poll)))))

    (poll)))

;; The holders, made below from `connect` and `disconnect`.
(var vpn nil)

(fn check-region [holder region loc]
  "Tell HOLDER's user if traffic leaves from LOC rather than REGION."
  (when (and region loc (not= region loc))
    (message (.. "traffic leaves from " loc ", but " holder " needs " region
                 ": choose a server there in Proton VPN"))))

;; Whether this module is connecting, until traffic flows or it gives up.
(local connecting (atom false))

(fn notify-holders [loc]
  "Check the current holders' regions against LOC, then call their
  :on-ready callbacks."
  (doseq [[holder {: on-ready : region}] (vpn.held)]
         (check-region holder region loc)
         (when (= :function (type on-ready))
           (let [(ok err) (pcall on-ready)]
             (when (not ok) (log.ef "on-ready failed: %s" err))))))

(fn start-tunnel [before]
  "Start the service, then tell the holders once traffic no longer leaves
  from BEFORE."
  (scutil [:start service]
          (fn [code _ err]
            (if (not= code 0)
                (do
                  (reset! connecting false)
                  (message (.. "couldn't connect: " err)))
                (wait-for-tunnel before
                                 (fn [ip loc]
                                   (reset! connecting false)
                                   (message (.. "connected as " ip
                                                (if loc (.. " in " loc) "")))
                                   (notify-holders loc))
                                 #(do
                                    (reset! connecting false)
                                    (message "connected, but no traffic goes through it")))))))

(fn connect [holder]
  (status (fn [current]
            (if (= current :Connected)
                (log.i "already connected; leaving the connection alone")
                (do
                  (message (.. "connecting for " holder "…"))
                  (reset! connecting true)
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

(set vpn (holders.new {:acquire connect :release disconnect : linger}))

(fn hold [holder ?on-ready ?region]
  "Keep the VPN connected on behalf of HOLDER, connecting it if needed. When
  this connects it, ?ON-READY is called once traffic flows through the tunnel,
  e.g. to reload a page that loaded before. With ?REGION, a country code such
  as KR, HOLDER is told if traffic leaves from elsewhere: once it flows, or at
  once if the VPN is up already."
  (vpn.hold holder {:on-ready ?on-ready :region ?region})
  (when ?region
    (status (fn [current]
              (when (and (= current :Connected) (not (deref connecting)))
                (exit-ip (fn [_ loc]
                           (check-region holder ?region loc)))))))
  nil)

(fn release [holder]
  "Drop HOLDER's claim; disconnect after a grace period once none remain, if
  this module connected it."
  (vpn.release holder))

{: hold : release :holders vpn.holders : status : owned?}
