(ns kmet.tui.components.editing
  "Shared editing primitives for input and editor components.
   Grapheme cluster navigation, paste marker handling, kill ring, and undo
   stack."
  (:require [clojure.string :as str]
            [kmet.tui.unicode :as unicode]))

;; ─── Grapheme helpers ──────────────────────────────────────────────────────
;; Unicode cluster rules live in kmet.tui.unicode; this namespace adapts
;; them to string segments for cursor movement.

(def undo-stack-limit
  "Most undo snapshots retained per editor/input stack (pi: UNDO_STACK_LIMIT)."
  1000)

(defn push-undo-snapshot
  "Push VALUE onto the vector in STACK-ATOM, dropping the oldest snapshot
   past UNDO-STACK-LIMIT."
  [stack-atom value]
  (swap! stack-atom
         (fn [stack]
           (if (>= (count stack) undo-stack-limit)
             (conj (subvec (vec stack) 1) value)
             (conj stack value)))))

(defn grapheme-segments
  "Return a vector of {:text str :start idx} for each grapheme cluster in s."
  [s]
  (let [n (count s)]
    (loop [i 0 segs []]
      (if (>= i n)
        segs
        (let [end (:end (unicode/grapheme-step s i n))]
          (recur end (conj segs {:text (subs s i end) :start i})))))))

(defn grapheme-left
  "Move cursor one grapheme cluster left."
  [s pos]
  (if (<= pos 0)
    0
    (let [segments (grapheme-segments (subs s 0 pos))]
      (:start (last segments)))))

(defn grapheme-right
  "Move cursor one grapheme cluster right."
  [s pos]
  (let [n (count s)]
    (if (>= pos n)
      n
      (let [segments (grapheme-segments (subs s pos))
            first-seg (first segments)]
        (if first-seg
          (+ pos (count (:text first-seg)))
          n)))))

(defn grapheme-at
  "Return the grapheme cluster at cursor position (or empty string if at end)."
  [s pos]
  (if (>= pos (count s))
    ""
    (let [segments (grapheme-segments (subs s pos))
          first-seg (first segments)]
      (if first-seg
        (:text first-seg)
        ""))))

(defn grapheme-at-or-space
  "Return the grapheme cluster at cursor position, or space if at end."
  [s pos]
  (if (>= pos (count s))
    " "
    (let [segments (grapheme-segments (subs s pos))
          first-seg (first segments)]
      (:text first-seg " "))))

;; ─── Paste marker helpers ──────────────────────────────────────────────────
;; Paste markers ([paste #N ...]) are stored in the editor's paste store and
;; replaced with a short marker. These helpers treat a marker as a single
;; atomic unit: cursor movement, deletion, and word-wrap never break inside
;; one.

(def ^:private paste-marker-prefix
  "Literal prefix of a paste marker: [paste #"
  "[paste #")

(defn find-paste-markers-in-line
  "Find complete paste markers with canonical positive IDs in a single line.
   Accept pi's optional line/character count (pi: PASTE_MARKER_SINGLE).
   Returns {:id int :start int :end int}, with :end past the closing bracket."
  [line]
  (loop [offset 0, found []]
    (if-let [idx (clojure.string/index-of line paste-marker-prefix offset)]
      (if-let [end-idx (clojure.string/index-of line "]" (+ idx 1))]
        (let [match (re-matches #"([1-9]\d*)(?: (?:\+\d+ lines|\d+ chars))?"
                                (subs line (+ idx (count paste-marker-prefix)) end-idx))
              id (some-> match second parse-long)]
          (if id
            (recur (inc end-idx) (conj found {:id id :start idx :end (inc end-idx)}))
            (recur (+ idx (count paste-marker-prefix)) found)))
        found)
      found)))

(defn segment-with-markers
  "Return grapheme segments of s (via base-segmenter), merging each complete
   paste marker (whose id is in valid-ids) into a single atomic segment.
   Mirrors pi's segmentWithMarkers (tui/src/components/editor.ts)."
  [s base-segmenter valid-ids]
  (let [ranges (->> (find-paste-markers-in-line s)
                    (filter #(contains? valid-ids (:id %)))
                    (mapv (juxt :start :end)))
        n (count ranges)]
    (if (zero? n)
      (base-segmenter s)
      (loop [segs (vec (base-segmenter s))
             out []
             pending nil          ;; {:text str :start int}
             pending-range -1     ;; index of the range pending belongs to
             rng-idx 0]           ;; current range cursor (monotonic)
        (if (empty? segs)
          (if pending (conj out pending) out)
          (let [pos (:start (first segs))
                ;; Advance past ranges that end at or before this segment
                rng-idx (loop [i rng-idx]
                          (if (and (< i n) (>= pos (second (nth ranges i))))
                            (recur (inc i))
                            i))
                in-marker? (and (< rng-idx n)
                                (>= pos (first (nth ranges rng-idx)))
                                (< pos (second (nth ranges rng-idx))))]
            (cond
              ;; Inside a marker, continuing the current one
              (and in-marker? pending (= pending-range rng-idx))
              (recur (subvec segs 1) out
                     (update pending :text str (:text (first segs)))
                     pending-range rng-idx)

              ;; Inside a (new) marker — flush pending, start a new one
              in-marker?
              (recur (subvec segs 1)
                     (if pending (conj out pending) out)
                     {:text (:text (first segs)) :start pos}
                     rng-idx rng-idx)

              ;; Outside markers — flush pending and emit the segment
              :else
              (recur (subvec segs 1)
                     (if pending (conj (conj out pending) (first segs)) (conj out (first segs)))
                     nil -1 rng-idx))))))))

(defn paste-marker?
  "True if s starts with a paste marker ([paste #...)."
  [s]
  (clojure.string/starts-with? s "[paste #"))

(defn renumber-paste-markers-in-line
  "Rewrite paste markers in line according to id->new (old-id → new-id).
   Markers whose id is not in the map are left unchanged."
  [line id->new]
  (let [markers (find-paste-markers-in-line line)]
    (if (empty? markers)
      line
      (loop [markers markers, out [], cursor 0]
        (if (empty? markers)
          (apply str (conj out (subs line cursor)))
          (let [{:keys [id start end]} (first markers)
                old-text (subs line start end)
                new-id (get id->new id)
                new-text (if new-id
                           (clojure.string/replace old-text (str "#" id) (str "#" new-id))
                           old-text)]
            (recur (rest markers) (conj out (subs line cursor start) new-text) end)))))))

(defn expand-paste-markers-in-line
  "Replace each paste marker in line whose id has content in store with that
   content, literally and in one pass: a marker's id must match exactly
   (#1 never claims #10), and inserted content is never rescanned, so marker
   text inside a paste stays as pasted. Other markers are left unchanged."
  [line store]
  (loop [markers (find-paste-markers-in-line line), out [], cursor 0]
    (if (empty? markers)
      (apply str (conj out (subs line cursor)))
      (let [{:keys [id start end]} (first markers)
            content (get store id)]
        (recur (rest markers)
               (conj out (subs line cursor start) (or content (subs line start end)))
               end)))))

(defn decode-csi-u
  "Decode CSI-u encoded control bytes (ESC [ <codepoint> ; 5 u) back to
   literal control characters. Lowercase a-z → ctrl+letter, uppercase A-Z →
   ctrl+shift+letter. Mirrors pi's paste handling (editor.ts)."
  [text]
  (clojure.string/replace text #"\u001b\[(\d+);5u"
                          (fn [[match code-str]]
                            (let [cp (parse-long code-str)]
                              (cond
                                (and (>= cp 97) (<= cp 122)) (str (char (- cp 96)))
                                (and (>= cp 65) (<= cp 90)) (str (char (- cp 64)))
                                :else match)))))

(defn normalize-paste-text
  "Normalize pasted text line endings (pi editor.ts normalizeText): \r\n and
   lone \r become \n so multi-line pastes split on any newline convention
   (terminals send CR for Enter/line breaks in raw mode), and tabs expand to
   4 spaces (a literal tab byte renders at the terminal's tab stop, which
   mismatches the editor's width accounting — tabs are indentation, not
   paste content)."
  [text]
  (-> text
      (clojure.string/replace "\r\n" "\n")
      (clojure.string/replace "\r" "\n")
      (clojure.string/replace "\t" "    ")))

(defn filter-paste-printable
  "Keep printable characters plus newlines (pi handlePaste filteredText):
   chars below 32 other than newline are control bytes, not paste content.
   Runs after decode + normalize so decoded control bytes (e.g. CSI-u) are
   filtered too — pi decodes first, then filters, so only newlines survive."
  [text]
  (apply str (filter #(or (= % \newline) (>= (int %) 32)) text)))

(defn smart-path-spacing
  "If text starts with a path marker (/ ~ .) and prev-char is a word character,
   prepend a space so the pasted path doesn't merge with the preceding word.
   Mirrors pi's smart path spacing in paste handling."
  [text prev-char]
  (if (and (seq text)
           (re-find #"^[/~.]" text)
           prev-char
           (re-find #"\w" (str prev-char)))
    (str " " text)
    text))

;; ─── Kill ring ─────────────────────────────────────────────────────────────

(defrecord KillRing [entries])

(def ^:private max-kill-ring-entries
  "Bound on retained kill-ring entries (kmet-specific: pi's KillRing is
   uncapped, but a long session would otherwise retain every string ever
   killed). Emacs' kill-ring-max default — yank-pop cycles the retained
   entries, the oldest dropped first."
  60)

(defn make-kill-ring []
  (map->KillRing {:entries (atom [])}))

(defn kill-ring-push
  "Push text onto the kill ring.
   Options:
     :prepend    — prepend text to last entry (instead of append)
     :accumulate — merge with the last entry instead of creating a new one

   A non-accumulating push past max-kill-ring-entries drops the oldest
   entry."
  [kr text & {:keys [prepend accumulate]}]
  (when (seq text)
    (swap! (:entries kr)
           (fn [es]
             (if (and accumulate (seq es))
               (let [last-entry (peek es)]
                 (conj (vec (butlast es))
                       (if prepend (str text last-entry) (str last-entry text))))
               (let [es (conj (vec es) text)]
                 (if (> (count es) max-kill-ring-entries)
                   (vec (take-last max-kill-ring-entries es))
                   es)))))))

(defn kill-ring-peek
  "Return the most recent kill ring entry."
  [kr]
  (peek @(:entries kr)))

(defn kill-ring-rotate
  "Rotate the kill ring (put last entry at front)."
  [kr]
  (swap! (:entries kr)
         (fn [es]
           (if (> (count es) 1)
             (into [(peek es)] (vec (butlast es)))
             es))))

(defn kill-ring-length
  "Number of entries in the kill ring."
  [kr]
  (count @(:entries kr)))

;; ─── Word navigation (single-line) ─────────────────────────────────────────

(defn word-boundary-left
  "Find cursor position after moving one word backward in a single line."
  [text pos]
  (let [n (count text)
        pos (min pos n)]
    (if (<= pos 0) 0
        (let [before (subs text 0 pos)
              no-trail (clojure.string/replace before #"\s+$" "")
              trimmed (count no-trail)]
          (if (zero? trimmed) 0
              (let [last-char (subs no-trail (dec trimmed))
                    word-char? (boolean (re-find #"^\w" last-char))]
                (loop [i (dec trimmed)]
                  (if (<= i 0) 0
                      (let [c (subs text i (inc i))
                            is-word (re-find #"^\w" c)
                            is-space (re-find #"^\s" c)]
                        (cond
                          is-space (if word-char?
                                     (inc i)
                                     (recur (dec i)))
                          word-char? (if is-word (recur (dec i)) (inc i))
                          :else (if is-word (inc i) (recur (dec i)))))))))))))

(defn word-boundary-right
  "Find cursor position after moving one word forward in a single line.
   Pure Clojure replacement for BreakIterator-based word boundary detection."
  [text pos]
  (let [n (count text)]
    (if (>= pos n) n
        ;; Skip whitespace after current position
        (let [after (subs text pos)
              skip-ws (count (take-while #(re-find #"^\s" (str %)) after))
              start (+ pos skip-ws)]
          (if (>= start n)
            n
            ;; Find end of next word (transition to whitespace or punctuation)
            (let [rest-text (subs text start)
                  word-len (count (take-while #(re-find #"^\w" (str %)) rest-text))]
              (if (pos? word-len)
                (+ start word-len)
                ;; If no word chars, skip one non-space character
                (let [non-ws-len (count (take-while #(not (re-find #"^\s" (str %))) rest-text))]
                  (+ start (max 1 non-ws-len))))))))))