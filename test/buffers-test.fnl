(local is (require :lib.testing.assert))
(local buffers (require :buffers))
(local {: map} (require :lib.core))
(local str (require :lib.string))

(fn names [entries]
  (str.join " " (map #(.. $1.window (if $1.tab (.. ":" $1.tab.title) ""))
                     entries)))

(describe :Buffers (fn []
                     (it "lists each window's tab, then hidden tabs, the current last"
                         (fn []
                           (is.eq? (names (buffers.buffer-entries [{:window :editor}
                                                                   {:window :safari
                                                                    :tabs [{:title :a}
                                                                           {:title :b
                                                                            :selected? true}
                                                                           {:title :c}]}
                                                                   {:window :finder
                                                                    :current? true
                                                                    :tabs [{:title :home
                                                                            :selected? true}
                                                                           {:title :docs}]}]))
                                   "editor safari:b safari:a safari:c finder:docs finder:home"
                                   "buffer order")))
                     (it "keeps windows without tabs as they were"
                         (fn []
                           (is.eq? (names (buffers.buffer-entries [{:window :a
                                                                    :tabs []}
                                                                   {:window :b
                                                                    :current? true}]))
                                   "a b" "plain windows")))))
