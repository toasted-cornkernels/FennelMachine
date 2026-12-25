"
Convert a date and time between time zones: pick it in the org-style
calendar (lib/read-date), e.g. `12/25 16:00 EST`, then the zone to convert to,
e.g. `CET`. The zones show the converted time as you type; RET shows it in the
echo area and copies it.
"
(require-macros :lib.clojure)
(ns timeconvert
  (:require [lib.core :refer [map remove concat take distinct index-by reduce-kv
                              assoc! count]]
            [lib.minibuffer :as minibuffer]
            [lib.read-date :as read-date]
            [lib.tz :as tz]))

(def recent-key "timeconvert.recent")
(def max-recent 8)

(defn recent-zones []
  (or (hs.settings.get recent-key) []))

(defn remember [zone]
  (hs.settings.set recent-key
                   (take max-recent
                         (concat [zone] (remove #(= $1 zone) (recent-zones))))))

(defn ordered-zones
  "Zone ids: recently used, the local zone, the world clock's, popular, the rest."
  []
  (distinct (concat (recent-zones)
                    [(tz.local-zone)]
                    (map (fn [[z]] z) (. (require :sysinfo) :cities))
                    tz.popular
                    (map (fn [z] z.id) (tz.zones)))))

(defn zone-candidates [from]
  (let [info (index-by (fn [z] z.id) (tz.zones))
        names (into {} (. (require :sysinfo) :cities))
        abbreviations (reduce-kv
                       (fn [acc alias z]
                         (assoc! acc z (.. (or (. acc z) "") " " alias)))
                       {}
                       tz.aliases)]
    (map (fn [id]
           (let [z (. info id)
                 c (tz.components id from.instant)]
             {:text id
              : id
              :keywords (.. (if z (.. z.city " " z.country " " z.code) "")
                            " " (or (. names id) "") (or (. abbreviations id) "")
                            " " c.abbr)
              :annotation (.. (if z (.. z.country "   ") "")
                              (read-date.stamp c true) " "
                              (tz.offset-string c.offset))}))
         (ordered-zones))))

(defn show-result [from zone]
  (let [text (read-date.stamp (tz.components zone from.instant) true)]
    (remember zone)
    (hs.pasteboard.setContents text)
    (minibuffer.message (.. from.text " = " text "  (copied)"))))

(defn convert
  "Read a date and time, then the zone to convert it to."
  []
  (read-date.read-date
   {:prompt "Convert"
    :on-accept
    (fn [from]
      (minibuffer.completing-read
       (.. "Convert " from.text " to: ")
       (zone-candidates from)
       {:on-accept (fn [candidate input]
                     (if-let [zone (if candidate candidate.id (tz.lookup input))]
                       (show-result from zone)
                       (minibuffer.message (.. "Unknown time zone: " input))))}))}))

(defn history-count [] (count (recent-zones)))

(defn clear-history
  "Forget the recently used zones."
  []
  (hs.settings.clear recent-key))

{: convert : history-count : clear-history}
