(ns kmet.tui.test-unicode
  "Cross-checks the shared unicode cluster walker against both width
   calculation and editing cursor segmentation."
  (:require [clojure.test :as t]
            [kmet.tui.components.editing :as edit]
            [kmet.tui.unicode :as unicode]
            [kmet.tui.utils :as u]))

(def ^:private corpus
  ["abc" "中文" "e\u0301" "m\u0301" "a\nb\r\nc"
   "\ud83d\ude80 rocket"
   "\ud83c\uddef\ud83c\uddf5"
   "\ud83d\udc68\u200d\ud83d\udc69\u200d\ud83d\udc67"
   "\ud83d\udc69\u200d\ud83d\udcbb"
   "\ud83d\udc4d\ud83c\udffd"
   "\ud83d\udc69\ud83c\udffd\u200d\ud83d\udcbb"
   "\u261d\ud83c\udfff"
   "\u2764\ufe0f\u200d\ud83d\udd25"
   "\u23fa\ufe0f"
   "\u00a9\ufe0f"
   "\u0023\ufe0f\u20e3"
   "x\ud800\udc00y"
   "a\u200bb"
   "a\u200db"
   "a\ufe0fb"
   "a\u2060b"
   "tab\tthen \u4e2d"
   "\ud83d\udc68\ud83c\udffd\u200d\ud83e\udd1d\u200d\ud83d\udc68\ud83c\udffc"])

(defn- walk [s]
  (let [n (count s)]
    (loop [i 0 out []]
      (if (>= i n)
        out
        (let [{:keys [end width]} (unicode/grapheme-step s i n)]
          (when-not (> end i)
            (throw (ex-info "grapheme-step did not advance" {:i i :end end :s s})))
          (recur end (conj out {:start i :end end :width width})))))))

(t/deftest cluster-widths-sum-to-visible-width
  (doseq [s corpus]
    (let [steps (walk s)]
      (t/is (= (u/visible-width s) (reduce + (map :width steps)))
            (str "width sum for " (pr-str s))))))

(t/deftest editing-segments-match-the-walker
  (doseq [s corpus]
    (let [steps (walk s)
          segs (edit/grapheme-segments s)]
      (t/is (= s (apply str (map :text segs)))
            (str "round-trip for " (pr-str s)))
      (t/is (= (mapv #(select-keys % [:start :text]) segs)
               (mapv (fn [{:keys [start end]}]
                       {:start start :text (subs s start end)})
                     steps))
            (str "boundaries for " (pr-str s))))))

(t/deftest emoji-and-combining-clusters-stay-whole
  (doseq [[s clusters] [["e\u0301" 1]
                        ["\ud83d\udc69\u200d\ud83d\udcbb" 1]
                        ["\ud83d\udc4d\ud83c\udffd" 1]
                        ["\ud83c\uddef\ud83c\uddf5" 1]
                        ["\u2764\ufe0f\u200d\ud83d\udd25" 1]
                        ["\u0023\ufe0f\u20e3" 1]
                        ["a\u0301b" 2]
                        ["a\u200db" 2]
                        ["a\ufe0fb" 2]]]
    (t/is (= clusters (count (edit/grapheme-segments s)))
          (str "cluster count for " (pr-str s))))
  (let [s "\ud83d\udc69\u200d\ud83d\udcbb"]
    (t/is (= s (edit/grapheme-at s 0)))
    (t/is (= (count s) (edit/grapheme-right s 0)))
    (t/is (zero? (edit/grapheme-left s (count s))))))
