"
Live dictation: whisper isn't a streaming model, so the recording's growing
tail (the buffer) is transcribed again and again by the small listener model,
and the words two passes in a row agree on are committed (LocalAgreement, as in
whisper_streaming). The buffer then starts after the committed words, keeping
each pass short. Pure: the caller does the audio and the HTTP.
"

(require-macros :lib.clojure)
(local {: map
        : filter
        : keep
        : some
        : every?
        : take
        : drop
        : subvec
        : reverse
        : range
        : reduce
        : assoc
        : conj!} (require :lib.core))

(local str (require :lib.string))

(local min-window 4)

; trim at a committed sentence end past this many seconds
(local max-window 8)

; trim at any committed word past this many seconds
(local quiet-window 3)
(local min-buffer 2)

; whisper's VAD drops speech in shorter buffers ; with nothing heard, keep only the last second or so

(fn new []
  "A fresh stream: nothing committed, the buffer starting at 0 s."
  {:committed [] :committed-end 0 :buffer-start 0 :previous [] :tentative []})

(fn norm [s]
  (: (: s :gsub "^%s+" "") :lower))

(fn punctuation? [s]
  (not= nil (: (norm s) :match "^[%p、。？！，]+$")))

(fn committed-text [st]
  (table.concat (map #$1.text st.committed)))

(fn same-time [hyp i]
  "How many tokens from the Ith on start at the same instant."
  (loop [n 1] (if (and (. hyp (+ i n))
                       (= (. hyp (+ i n) :start) (. hyp i :start)))
                  (recur (+ n 1))
                  n)))

(fn repeat-cut [hyp i k]
  "Where to cut HYP if the K tokens from the Ith on are said over and over."
  (let [times (if (< k 3) 4 3)]
    (when (and (<= (+ i (* k times) -1) (length hyp))
               (every? #(= (norm (. hyp (+ i $1) :text))
                           (norm (. hyp (+ i $1 k) :text)))
                       (range (* k (- times 1))))
               (not (punctuation? (. hyp i :text))))
      (+ i k k))))

(fn looping [hyp]
  "HYP up to where whisper starts going round in circles: a run of 4+ tokens
at the same instant (made up, not heard), or a run of tokens said again right
away (1-2 tokens three more times, or 3+ tokens twice more); the first two
go through (\"again and again\")."
  (let [cut (some (fn [i]
                    (if (>= (same-time hyp i) 4)
                        i
                        (some #(repeat-cut hyp i $1) (range 1 9))))
                  (range 1 (+ (length hyp) 1)))]
    (if cut (subvec hyp 0 (- cut 1)) hyp)))

(fn after-anchor [st tokens]
  "TOKENS after the committed text's end, where a pass words what's committed
differently: after the last word of it said near that time, else after that
time (whisper's times are rough, so the anchor comes first)."
  (let [last (. st.committed (length st.committed))
        word (and last (norm last.text))
        at (when (and word (not (punctuation? word)))
             (some (fn [i]
                     (let [tok (. tokens i)]
                       (when (and (= (norm tok.text) word)
                                  (< (math.abs (- tok.end st.committed-end))
                                     1.5))
                         i))) (range (length tokens) 0 -1)))]
    (if at
        (drop at tokens)
        (filter #(> $1.start (- st.committed-end 0.1)) tokens))))

(fn hypothesis [st words]
  "The tokens in WORDS (server times, relative to the buffer) past what is
committed already, with absolute times. A pass starts by saying again what's
committed inside the buffer, so that's skipped by its text; where whisper words
it differently, by its time (rough, so tokens repeating the committed tail
go too)."
  (let [tokens (keep (fn [w]
                       (when (not= (norm w.word) "")
                         {:text w.word
                          :start (+ st.buffer-start w.start)
                          :end (+ st.buffer-start w.end)}))
                     words)
        inside (filter #(> $1.end (+ st.buffer-start 0.05)) st.committed)
        same (loop [n 0] (if (and (< n (length inside)) (. tokens (+ n 1))
                                  (= (norm (. tokens (+ n 1) :text))
                                     (norm (. inside (+ n 1) :text))))
                             (recur (+ n 1))
                             n))
        tail (if (= same (length inside))
                 (drop same tokens)
                 (after-anchor st tokens))
        c st.committed
        n (length c)
        ;; the longest run (up to 5) of leading tokens that repeats the committed tail
        repeats (when (< same (length inside))
                  (some (fn [k]
                          (when (every? #(= (norm (. tail $1 :text))
                                            (norm (. c (+ (- n k) $1) :text)))
                                        (range 1 (+ k 1)))
                            k))
                        (range (math.min 5 n (length tail)) 0 -1)))]
    (looping (drop (or repeats 0) tail))))

(fn segment-words [segment]
  "SEGMENT's tokens (verbose_json) as {: word : start : end}, whole characters:
a token can hold part of a Korean or Japanese character, which the server sends
as U+FFFD, so tokens with one are merged with their neighbours and given the
segment text's bytes instead."
  (let [text (or segment.text "")
        bad "�"
        close-run (fn [{: out : p : run &as state} upto]
                    (if run
                        {:out (conj! out
                                     {:word (text:sub p (- upto 1))
                                      :start run.start
                                      :end run.end})
                         :p upto}
                        state))
        step (fn [state w]
               (let [word (or w.word "")]
                 (if (word:find bad 1 true)
                     (assoc state :run
                            {:start (if state.run state.run.start w.start)
                             :end w.end})
                     (let [at (text:find word state.p true)
                           {: out : p : run} (if (and state.run at)
                                                 (close-run state at)
                                                 state)]
                       ;; out of step with the text: keep it as sent
                       {:out (conj! out {: word :start w.start :end w.end})
                        :p (if (= at p) (+ p (length word)) p)
                        : run}))))]
    (. (close-run (reduce step {:out [] :p 1} (or segment.words []))
                  (+ (length text) 1)) :out)))

(fn sentence-end [st]
  "The end time of the last committed token that ends a sentence, or nil."
  (some #(when (: $1.text :match "[.?!。？！]%s*$") $1.end)
        (reverse st.committed)))

(fn commit! [st tokens]
  (doseq [tok tokens] (table.insert st.committed tok)
         (set st.committed-end (math.max st.committed-end tok.end))))

(fn agreeing [hyp prev]
  "The leading tokens of HYP that PREV has too, bar punctuation at HYP's end."
  (let [n (loop [i 1] (let [tok (. hyp i)
                            p (. prev i)]
                        (if (and tok p (= (norm p.text) (norm tok.text))
                                 (not (and (= i (length hyp))
                                           (punctuation? tok.text))))
                            (recur (+ i 1))
                            (- i 1))))]
    (take n hyp)))

(fn update [st words now silent?]
  "Take a pass's WORDS ({: word : start : end}, seconds into the buffer) over the
buffer as recorded up to NOW; SILENT? if the recording has been quiet for the
last second (only then is unheard audio let go). Commits what this pass and the last agree on,
holding back punctuation at the very end (whisper ends every pass with a
period). Returns the newly committed tokens."
  (let [hyp (hypothesis st words)
        agreed (agreeing hyp st.previous)]
    (commit! st agreed)
    ;; a pass that heard nothing (VAD on a short buffer) doesn't wipe out the last
    (when (or (> (length hyp) 0) silent?)
      (set st.previous (drop (length agreed) hyp)))
    (set st.tentative st.previous)
    ;; Keep the buffer short
    (let [window (- now st.buffer-start)
          at-sentence (sentence-end st)]
      (if (and silent? (= 0 (length st.previous)) (> window quiet-window))
          (do
            (set st.buffer-start (math.max st.committed-end (- now 1)))
            (set st.previous []))
          (and at-sentence (> window min-window)
               (> at-sentence st.buffer-start))
          (set st.buffer-start (math.min at-sentence (- now min-buffer)))
          (and (> window max-window) (> st.committed-end st.buffer-start))
          (set st.buffer-start (math.min st.committed-end (- now min-buffer))))
      (set st.buffer-start (math.max 0 st.buffer-start)))
    agreed))

(fn finish [st words]
  "At the end of the recording: commit all of the last pass's WORDS (over the
whole buffer), or the previous pass's if this one heard nothing."
  (let [hyp (hypothesis st words)]
    (commit! st (if (> (length hyp) 0) hyp st.previous)))
  (set st.previous [])
  (set st.tentative []))

(fn idle [st now]
  "Nothing was heard since the last pass, and nothing is pending: the buffer
can start later, up to NOW less the shortest buffer worth transcribing."
  (when (= 0 (length st.previous))
    (set st.buffer-start (math.max st.buffer-start st.committed-end
                                   (- now min-buffer)))))

(fn restart [st at]
  "Drop what's pending and go on from AT (seconds): after a pause, whatever was
said up to it is left out."
  (set st.previous [])
  (set st.tentative [])
  (set st.buffer-start (math.max st.buffer-start at)))

(fn tentative-text [st]
  (table.concat (map #$1.text st.tentative)))

(fn prompt [st]
  "The tail of the committed text before the buffer, to keep whisper in
context across trims. (What's committed inside the buffer stays out: whisper
would take it as already said and skip it.)"
  (let [t (table.concat (keep #(when (<= $1.end (+ st.buffer-start 0.05))
                                 $1.text)
                              st.committed))]
    (if (> (length t) 200)
        (: (t:sub -200) :gsub "^[\128-\191]+" "")
        t)))

(fn edit [old new]
  "How to turn the text OLD into NEW at its end: {: delete : insert}, DELETE
characters (code points) off OLD's end, then INSERT."
  (let [a (icollect [_ c (utf8.codes old)] c)
        b (icollect [_ c (utf8.codes new)] c)]
    (let [i (loop [i 1]
                  (if (and (. a i) (= (. a i) (. b i))) (recur (+ i 1)) i))]
      {:delete (- (length a) (- i 1))
       :insert (str.join (map utf8.char (drop (- i 1) b)))})))

{: new
 : segment-words
 : update
 : finish
 : idle
 : restart
 : committed-text
 : tentative-text
 : prompt
 : edit}
