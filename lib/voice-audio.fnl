"
WAV handling for the voice recorder (16 kHz mono 16-bit PCM, as ffmpeg writes
it): the last seconds of a recording still being written, for listening for
spoken controls, and the recorded parts of one that was paused. Plain Lua io.
"

(require-macros :lib.clojure)
(ns lib.voice-audio
  (:require [lib.core :refer [keep reduce]]))

(def bytes-per-second 32000)

(defn data-offset
  "Where the samples start in the open WAV F (ffmpeg puts a LIST chunk before
them), or nil."
  [f]
  (f:seek :set 0)
  (let [head (or (f:read 4096) "")]
    (when (and (= (head:sub 1 4) "RIFF") (= (head:sub 9 12) "WAVE"))
      (loop [pos 13]
        (when (<= (+ pos 7) (length head))
          (let [id (head:sub pos (+ pos 3))
                size (string.unpack "<I4" head (+ pos 4))]
            (if (= id "data")
                (+ pos 7)
                (recur (+ pos 8 size (% size 2))))))))))

(defn header
  "A WAV header for N bytes of 16 kHz mono 16-bit PCM."
  [n]
  (string.pack "<c4I4c4c4I4I2I2I4I4I2I2c4I4"
               "RIFF" (+ 36 n) "WAVE" "fmt " 16 1 1 16000 bytes-per-second 2 16
               "data" n))

(defn data-size
  "How many bytes of samples the WAV at PATH has so far, or nil."
  [path]
  (let [f (io.open path :rb)]
    (when f
      (let [offset (data-offset f)
            size (f:seek :end)]
        (f:close)
        (when offset (- size offset (% (- size offset) 2)))))))

(defn write [out parts]
  (let [o (io.open out :wb)]
    (when o
      (o:write (header (reduce #(+ $1 (length $2)) 0 parts)))
      (doseq [p parts] (o:write p))
      (o:close)
      out)))

(defn tail
  "The last SECONDS of the WAV at PATH, which may still be being written, as a
WAV at OUT; OUT, or nil."
  [path seconds out]
  (let [f (io.open path :rb)]
    (when f
      (let [offset (data-offset f)
            size (f:seek :end)]
        (if (not offset)
            (do (f:close) nil)
            (let [have (- size offset (% (- size offset) 2))
                  n (math.min have (* 2 (math.floor (/ (* seconds bytes-per-second) 2))))]
              (f:seek :set (+ offset (- have n)))
              (let [samples (or (f:read n) "")]
                (f:close)
                (write out [samples]))))))))

(defn splice
  "The parts of the WAV at PATH given by RANGES, {from to} byte offsets into
its samples (to nil: the end), joined as a WAV at OUT; OUT, or nil."
  [path ranges out]
  (let [f (io.open path :rb)]
    (when f
      (let [offset (data-offset f)
            size (f:seek :end)]
        (if (not offset)
            (do (f:close) nil)
            (let [have (- size offset)
                  parts (keep (fn [[from to]]
                                (let [a (math.max 0 (math.min from have))
                                      b (math.min have (or to have))]
                                  (when (> b a)
                                    (f:seek :set (+ offset a))
                                    (f:read (- b a)))))
                              ranges)]
              (f:close)
              (write out parts)))))))

{: data-size : tail : splice : header}
