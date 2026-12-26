"
Convert a date and time between time zones: pick it in the org-style
calendar (lib/read-date), e.g. `12/25 16:00 EST`, then the zone to convert to,
e.g. `CET`. The zones show the converted time as you type; RET shows it in the
echo area and copies it.
"

(require-macros :lib.clojure)
(local {: map
        : remove
        : concat
        : take
        : distinct
        : index-by
        : reduce-kv
        : assoc!
        : count} (require :lib.core))

(local minibuffer (require :lib.minibuffer))
(local read-date (require :lib.read-date))
(local tz (require :lib.tz))

(local recent-key :timeconvert.recent)
(local max-recent 8)

(fn recent-zones []
  (or (hs.settings.get recent-key) []))

(fn remember [zone]
  (hs.settings.set recent-key
                   (take max-recent
                         (concat [zone] (remove #(= $1 zone) (recent-zones))))))

(fn ordered-zones []
  "Zone ids: recently used, the local zone, the world clock's, popular, the rest."
  (distinct (concat (recent-zones) [(tz.local-zone)]
                    (map (fn [[z]] z) (. (require :sysinfo) :cities)) tz.popular
                    (map (fn [z] z.id) (tz.zones)))))

(fn zone-candidates [from]
  (let [info (index-by (fn [z] z.id) (tz.zones))
        names (into {} (. (require :sysinfo) :cities))
        abbreviations (reduce-kv (fn [acc alias z]
                                   (assoc! acc z
                                           (.. (or (. acc z) "") " " alias)))
                                 {} tz.aliases)]
    (map (fn [id]
           (let [z (. info id)
                 c (tz.components id from.instant)]
             {:text id
              : id
              :keywords (.. (if z (.. z.city " " z.country " " z.code) "") " "
                            (or (. names id) "") (or (. abbreviations id) "")
                            " " c.abbr)
              :annotation (.. (if z (.. z.country "   ") "")
                              (read-date.stamp c true) " "
                              (tz.offset-string c.offset))}))
         (ordered-zones))))

(fn show-result [from zone]
  (let [text (read-date.stamp (tz.components zone from.instant) true)]
    (remember zone)
    (hs.pasteboard.setContents text)
    (minibuffer.message (.. from.text " = " text "  (copied)"))))

(fn convert []
  "Read a date and time, then the zone to convert it to."
  (read-date.read-date {:prompt :Convert
                        :on-accept (fn [from]
                                     (minibuffer.completing-read (.. "Convert "
                                                                     from.text
                                                                     " to: ")
                                                                 (zone-candidates from)
                                                                 {:on-accept (fn [candidate
                                                                                  input]
                                                                               (if-let [zone
                                                                                        (if candidate
                                                                                            candidate.id
                                                                                            (tz.lookup input))]
                                                                                       (show-result from
                                                                                                    zone)
                                                                                       (minibuffer.message (.. "Unknown time zone: "
                                                                                                               input))))}))}))

(fn history-count [] (count (recent-zones)))

(fn clear-history []
  "Forget the recently used zones."
  (hs.settings.clear recent-key))

{: convert : history-count : clear-history}
