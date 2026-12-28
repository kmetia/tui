(ns kmet.tui.utils
  "Text width calculation and wrapping utilities."
  (:require [clojure.string :as str]
            [kmet.tui.terminal-image :as img]
            [kmet.tui.unicode :as unicode]))

;; ─── Cursor marker ────────────────────────────────────────────────────────
;; Zero-width APC sequence emitted at cursor position for IME positioning.
;; TUI finds this marker and positions the hardware cursor there.
(def ^:const CURSOR-MARKER "\u001b_km:c\u0007")

;; ─── ANSI escape sequences ────────────────────────────────────────────────
;; CSI (ESC [...) and OSC (ESC ] ... ST) sequences. OSC 8 hyperlinks
;; (ESC ]8;;url ESC\) are zero-width metadata but must be recognized so they
;; don't count toward visible width. OSC is terminated by BEL, ESC\ or 0x9C
;; (pi: ansi-regex). The scanner below is the one implementation; the tests
;; pin it against an independent regex, so the TUI needs no kmet.libs.text
;; dependency.

;; ansi-code-at lives in the ANSI-window-slicing section below; the
;; truncation walk reaches it through this declaration.
(declare ansi-code-at ansi-line-end-reset)

(defn- ansi-sequence-end
  "End index (exclusive) of the ANSI escape sequence starting at index I of
   S when one starts there, nil otherwise. Hand-rolled ANSI CSI/OSC scanner
   at I: the same language as the shared regex in `kmet.libs.text`,
   including what that regex does NOT match: private-parameter CSI like
   \"ESC[?25l\" and an OSC body interrupted by a bare ESC stay literal text.
   Used by both hosts; the utils test suite pins this scanner against an
   independent regex on a corpus (all strings up to length 4 over the escape
   alphabet plus a longer sample)."
  [s i]
  (let [n (count s)]
    (when (and (< i n) (= \u001b (nth s i)) (< (inc i) n))
      (let [c (nth s (inc i))]
        (cond
          ;; CSI: ESC [ [0-9;]* final-byte
          (= c \[)
          (loop [j (+ i 2)]
            (if (>= j n)
              nil
              (let [ch (int (nth s j))]
                (cond
                  (or (= ch 0x3b) (<= 0x30 ch 0x39)) (recur (inc j))
                  (or (<= 0x41 ch 0x5a) (<= 0x61 ch 0x7a)) (inc j)
                  :else nil))))
          ;; OSC: ESC ] … BEL | ST | 0x9c. The regex body excludes ESC, so a
          ;; bare ESC inside fails the match (an ESC at the end cannot start
          ;; ST either). BEL/ESC are found with str/index-of, native on both
          ;; hosts; the rare single-byte ST is searched only inside the body
          ;; before the first BEL/ESC, so a long OSC body never becomes an
          ;; interpreted per-character walk (the old loop was slower than
          ;; the regex on a 16 KB unterminated OSC on both hosts).
          (= c \])
          (let [j (+ i 2)
                bel (str/index-of s "\u0007" j)
                esc (str/index-of s "\u001b" j)
                cand (cond (nil? bel) esc (nil? esc) bel :else (min bel esc))
                st9c (if cand
                       (when-let [k (str/index-of (subs s j cand) "\u009c")]
                         (+ j k))
                       (str/index-of s "\u009c" j))]
            (cond
              (and st9c (or (nil? cand) (< st9c cand))) (inc st9c)
              (and cand (= cand bel)) (inc bel)
              cand (when (and (< (inc cand) n)
                              (= 0x5c (int (nth s (inc cand)))))
                     (+ cand 2))
              :else nil))
          :else nil)))))

(defn strip-ansi-native
  "Remove ANSI sequences with the hand-rolled scanner: str/index-of seeds
   each search (native on both hosts), ansi-sequence-end consumes the
   sequence, and a non-sequence ESC is kept as literal text, matching the
   shared regex strip. The scanner is the TUI's only strip path: ~5x faster
   than the regex on Jolt for styled lines and ~3x for no-escape strings."
  [s]
  (let [n (count s)]
    (loop [pos 0 out nil]
      (if (>= pos n)
        (or out s)
        (let [idx (str/index-of s "\u001b" pos)]
          (if (nil? idx)
            (str (or out "") (subs s pos))
            (if-let [end (ansi-sequence-end s idx)]
              (recur end (str (or out "") (subs s pos idx)))
              (recur (inc idx) (str (or out "") (subs s pos (inc idx)))))))))))

(defn- strip-ansi
  "Remove ANSI CSI/OSC sequences from S — the one implementation behind
   strip-ansi-codes and visible-width. Always the scanner: Jolt's regex
   engine is irregex (17 µs vs 3.4 µs on a styled 100-char line), and the
   scanner also keeps the TUI independent of `kmet.libs.text` on bb/JVM,
   where java.util.regex would be faster (~4.6 µs vs ~8 µs). Plain ASCII
   lines still take visible-width's fast path."
  [s]
  (strip-ansi-native s))

;; pi: SEGMENT_RESET — full SGR + OSC 8 reset appended to every non-image line
;; by applyLineResets so a truncated line can never leave active attributes
;; or an open hyperlink bleeding into the next line.
(def ^:const SEGMENT-RESET "\u001b[0m\u001b]8;;\u0007")

;; OSC 8 hyperlink close for truncation (pi: getActiveOsc8Close). When
;; truncate-to-width cuts through a hyperlink label, the retained prefix
;; would leave the link open — the close must be emitted before the
;; ellipsis so following text isn't swallowed by the link.
(def ^:private osc-8-link-re #"\u001b\]8;[^\u0007\u001b\u009c]*(?:\u001b\\|\u0007|\u009c)")

(defn- active-osc-8-close
  "Close sequence for the last open OSC 8 hyperlink in S, or \"\" when none
   is open. A link is open when its `params;url` body has a ';' and a
   non-empty url; a bare `\u001b]8;;\u0007` close resets it. The close reuses
   the link's terminator (BEL or ST) like pi (pi: parseOsc8Hyperlink /
   formatOsc8Close)."
  [s]
  (when (str/includes? s "\u001b]8;")
    (let [term (reduce (fn [term code]
                         (let [term-len (cond
                                          (str/ends-with? code "\u0007") 1
                                          (str/ends-with? code "\u001b\\") 2
                                          :else 1)
                               body (subs code 4 (- (count code) term-len))
                               sep (str/index-of body ";")]
                           (cond
                             ;; no separator — not a link, state unchanged (pi: undefined)
                             (nil? sep) term
                             ;; empty url — a close, resets the active link (pi: null)
                             (>= (inc sep) (count body)) nil
                             :else (if (str/ends-with? code "\u0007") "\u0007" "\u001b\\"))))
                       nil
                       (re-seq osc-8-link-re s))]
      (when term (str "\u001b]8;;" term)))))

;; ANSI sequences (CSI, OSC, APC) recognized while expanding tabs (pi:
;; extractAnsiCode). The cursor marker is an APC (ESC _ ... BEL).
(def ^:private ANSI-OR-TAB-RE
  #"\u001b\[[0-9;]*[a-zA-Z]|\u001b\][^\u0007\u001b\u009c]*(?:\u001b\\|\u0007|\u009c)|\u001b_[^\u0007\u001b\u009c]*(?:\u001b\\|\u0007|\u009c)|\t")

(defn normalize-terminal-output
  "Port of pi's normalizeTerminalOutput: decompose the Thai/Lao AM vowel
   (precomposed \u0e33/\u0eb3 have ambiguous width; the decomposed form
   renders correctly) and expand tabs to 3 spaces, preserving ANSI
   sequences. Tabs would otherwise render at the terminal's own tab stops,
   breaking the width math (pi expands to 3 spaces)."
  [s]
  ;; Early out: neither replacement can fire and the tab branch cannot run
  ;; unless one of the three trigger characters is present. This runs once per
  ;; line per frame over the whole transcript, so skipping the two no-op
  ;; replaces for the common line (neither Thai/Lao AM nor a tab) is worth the
  ;; extra scan.
  (if (or (clojure.string/includes? s "\u0e33")
          (clojure.string/includes? s "\u0eb3")
          (clojure.string/includes? s "\t"))
    (let [s (-> s
                (clojure.string/replace "\u0e33" "\u0e4d\u0e32")
                (clojure.string/replace "\u0eb3" "\u0ecd\u0eb2"))]
      (if (clojure.string/includes? s "\t")
        (clojure.string/replace s ANSI-OR-TAB-RE
                                (fn [m] (if (= m "\t") "   " m)))
        s))
    s))

;; ─── Width calculation ─────────────────────────────────────────────────────
;; Unicode data and grapheme-cluster rules live in kmet.tui.unicode; this
;; section keeps the ANSI handling and the width fast paths.

(defn- ranges->char-class
  "Java regex character class matching any code point in the [start end]
   RANGES (astral ranges use \\x{…}, which Java accepts as a code point)."
  [ranges]
  (str "["
       (str/join "" (map (fn [[a b]]
                           (if (= a b)
                             (format "\\x{%X}" a)
                             (format "\\x{%X}-\\x{%X}" a b)))
                         ranges))
       "]"))

(def ^:private bmp-wide-ranges
  "The wide half of `char-width` as data: the CJK / East-Asian-Wide ranges
   plus the default-emoji-presentation emoji that sit in the BMP
   (U+231A-U+2B55 and friends). The astral emoji ranges are not here — those
   code points go to the walker."
  (concat unicode/cjk-ranges
          (keep (fn [[a b]]
                  (cond
                    (>= a 0x10000) nil
                    (>= b 0x10000) [a 0xFFFF]
                    :else [a b]))
                unicode/wide-emoji-ranges)))

(def ^:private bmp-wide-re
  "`bmp-wide-ranges` compiled: `plain-char-width` adds one column per match."
  (re-pattern (ranges->char-class bmp-wide-ranges)))

(def ^:private all-bmp-wide-re
  "`bmp-wide-ranges` repeated: a word of only 2-column BMP code points
   (CJK, Hangul, fullwidth, BMP emoji) has width 2 x its char count, so a
   long one can be sliced natively instead of walked code point by code
   point (`split-long-word`)."
  (re-pattern (str (ranges->char-class bmp-wide-ranges) "+")))

(def ^:private walker-ranges
  "Code points whose width a per-character sum gets wrong, i.e. the ones the
   grapheme walker must decide: shared extenders and zero-width ranges,
   regional indicators/skin-tone modifiers, and every non-BMP code point — the
   walker steps by code point, so on a UTF-16 host an astral character is one
   grapheme the arithmetic path would count as two. BMP-wide code points are
   NOT here: the arithmetic path's wide term (`bmp-wide-re`) covers them."
  (concat unicode/extend-ranges unicode/zero-width-ranges [[0x10000 0x10FFFF]]))

(def ^:private width-special-re
  "Presence scan for a code point the width can't simply count as 1: the
   union of the walker set and the BMP-wide set. A string of accents, box
   drawing or punctuation misses it and stays on the narrow arithmetic path
   with exactly one scan; a CJK/emoji/combining string matches."
  (re-pattern (ranges->char-class (concat walker-ranges bmp-wide-ranges))))

(def ^:private walker-re
  "`walker-ranges` compiled: the code points the grapheme walker must decide."
  (re-pattern (ranges->char-class walker-ranges)))

(defn- width-path
  "Classify S (which already has a non-ASCII code point): :walker (the
   grapheme walker must decide), :wide (BMP-wide arithmetic) or :narrow
   (arithmetic, no wide code point). The presence scan runs for every
   non-ASCII string; the walker scan only for one that has a wide-or-walker
   code point."
  [s]
  (cond
    (not (re-find width-special-re s)) :narrow
    (re-find walker-re s) :walker
    :else :wide))

(def ^:private plain-control-re
  "Control characters `char-width` gives 0 (tab is handled separately — 3)."
  #"[\u0000-\u0008\u000a-\u001f]")

(defn- plain-char-width
  "Sum of `char-width` for an S with no walker code point, WIDE? being
   `width-path`'s verdict: 1 per printable character, 2 per BMP-wide (CJK /
   default-emoji) code point, 0 per control, 3 per tab. The wide term is one
   whole-string `str/replace` (one native pass, no per-match allocation)."
  [s wide?]
  (let [base (+ (- (count s) (count (re-seq plain-control-re s)))
                (if (str/includes? s "\t") (* 2 (count (re-seq #"\t" s))) 0))]
    (if wide?
      (+ base (- (count (str/replace s bmp-wide-re "xx")) (count s)))
      base)))

(defn- grapheme-width-plain
  "Grapheme-aware width of an ANSI-free string, walked one code point at a
   time. Only for strings that actually contain a walker code point."
  [s]
  (loop [i 0, n (count s), total 0, prev-w 0]
    (if (>= i n) total
        (let [{w :width next-i :end} (unicode/grapheme-step s i n prev-w)]
          (recur next-i n (+ total w) w)))))

(defn- visible-width-plain
  "Visible width of a string that has NO ANSI escape codes.
   Skips the ANSI-stripping step for efficiency. Only strings with a code
   point the grapheme walker decides (`walker-ranges`) take the walk; BMP-wide
   text (CJK, Hangul, fullwidth, BMP emoji) and plain accents/box drawing are
   arithmetic — one `width-path` scan decides."
  [s]
  (if (empty? s) 0
      (if (re-find #"[^\u0020-\u007e]" s)
        (case (width-path s)
          :walker (grapheme-width-plain s)
          :wide (plain-char-width s true)
          :narrow (plain-char-width s false))
        (count s))))
(defn visible-width
  "Calculate the visible display width of a string in terminal columns.
   Strips ANSI escape codes before measuring. The printable-ASCII test runs
   FIRST: it matches any ESC byte too, so a plain line answers with `count`
   and never touches the strip, and a styled line pays one cheap scan
   before the strip (this is the per-line / per-grapheme hot path — the
   regex engine is the slowest primitive on Jolt). Non-ASCII or ESC text
   falls through to the ANSI-free walker, which itself fast-paths plain
   ASCII."
  [s]
  (if (empty? s) 0
      (if (re-find #"[^\u0020-\u007e]" s)
        (visible-width-plain
         (if (str/includes? s "\u001b")
           (strip-ansi s)
           s))
        (count s))))

;; ─── Truncation ─────────────────────────────────────────────────────────────

(declare slice-with-width)

(defn truncate-to-width
  "Truncate string to fit within max-width visible columns, appending
   ellipsis when truncated. Text that already fits within max-width is
   returned unchanged — the ellipsis is never added to fitting text (pi:
   truncateToWidth guards on max-width, not target). When the ellipsis
   alone doesn't fit, it is clipped to max-width (pi:
   truncateFragmentToWidth). ANSI escape codes are preserved for the kept
   prefix, so styling survives truncation. With PAD true the result is
   right-padded with spaces to exactly max-width visible columns (pi:
   truncateToWidth's pad flag) — short text keeps box borders aligned."
  ([s max-width] (truncate-to-width s max-width ""))
  ([s max-width ellipsis] (truncate-to-width s max-width ellipsis false))
  ([s max-width ellipsis pad]
   (let [pad-to (fn [result]
                  (if pad
                    (str result (apply str (repeat (max 0 (- max-width (visible-width result))) \space)))
                    result))]
     (cond
       (<= max-width 0) ""
       (empty? s) (pad-to "")
       (<= (visible-width s) max-width) (pad-to s)
       :else
       (let [e-width (visible-width ellipsis)
             target (- max-width e-width)]
         (if (>= e-width max-width)
           (let [clipped (truncate-to-width ellipsis max-width)]
             (pad-to (if (pos? (visible-width clipped)) clipped "")))
           (pad-to
            (if-not (or (clojure.string/includes? s "\u001b[")
                        (clojure.string/includes? s "\u001b]"))
              (let [sb (StringBuilder.)
                    n (count s)]
                (loop [i 0 total 0 prev-w 0]
                  (if (>= i n)
                    (str sb ellipsis)
                    (let [{:keys [width end]} (unicode/grapheme-step s i n prev-w)]
                      (if (<= (+ total width) target)
                        (do (.append sb (subs s i end))
                            (recur end (+ total width) width))
                        (str sb ellipsis))))))
              (let [text (:text (slice-with-width s 0 target :strict? true))]
                (str text (active-osc-8-close text) ellipsis))))))))))

;; ─── Word wrapping ──────────────────────────────────────────────────────────

;; ─── ANSI state tracking for wrapping (pi: AnsiCodeTracker) ────────────────
;; Keeps the active SGR attributes (and the open OSC 8 hyperlink) while
;; wrapping a styled line so continuation lines re-open the styles instead
;; of falling back to the terminal default (pi: wrapTextWithAnsi tracks the
;; active codes and prepends them at each line break).

(defrecord AnsiState [bold dim italic underline blink inverse hidden
                      strikethrough fg bg hyperlink hyperlink-term])

(defn- make-ansi-state
  []
  (map->AnsiState {:bold false :dim false :italic false :underline false
                   :blink false :inverse false :hidden false :strikethrough false
                   :fg nil :bg nil :hyperlink nil :hyperlink-term nil}))

(defn- ansi-process-sgr!
  "Process one SGR sequence (\"\\u001b[31m\" etc.) into the tracker state.
   Only SGR (ending in m) sequences are tracked — other CSI sequences like
   \"\\u001b[2J\" are cursor/screen operations, not attributes (pi:
   AnsiCodeTracker.process requires ansiCode.endsWith('m'))."
  [st sgr]
  (when (clojure.string/ends-with? sgr "m")
    (let [params (subs sgr 2 (max 2 (dec (count sgr))))]
      (if (or (empty? params) (= params "0"))
        (reset! st (make-ansi-state))
        (let [parts (clojure.string/split params #";")
              n (count parts)]
          (swap! st
                 (fn [acc]
                   (loop [i 0 acc acc]
                     (if (>= i n)
                       acc
                       (let [code (try (Integer/parseInt (nth parts i))
                                       (catch Exception _ -1))]
                         (cond
                           (and (= code 38) (< (+ i 2) n) (= (nth parts (inc i)) "5"))
                           (recur (+ i 3) (assoc acc :fg (str "38;5;" (nth parts (+ i 2)))))
                           (and (= code 38) (< (+ i 4) n) (= (nth parts (inc i)) "2"))
                           (recur (+ i 5) (assoc acc :fg (str "38;2;" (nth parts (+ i 2))
                                                              ";" (nth parts (+ i 3))
                                                              ";" (nth parts (+ i 4)))))
                           (and (= code 48) (< (+ i 2) n) (= (nth parts (inc i)) "5"))
                           (recur (+ i 3) (assoc acc :bg (str "48;5;" (nth parts (+ i 2)))))
                           (and (= code 48) (< (+ i 4) n) (= (nth parts (inc i)) "2"))
                           (recur (+ i 5) (assoc acc :bg (str "48;2;" (nth parts (+ i 2))
                                                              ";" (nth parts (+ i 3))
                                                              ";" (nth parts (+ i 4)))))
                           :else
                           (recur (inc i)
                                  (case code
                                    1 (assoc acc :bold true)
                                    2 (assoc acc :dim true)
                                    3 (assoc acc :italic true)
                                    4 (assoc acc :underline true)
                                    5 (assoc acc :blink true)
                                    7 (assoc acc :inverse true)
                                    8 (assoc acc :hidden true)
                                    9 (assoc acc :strikethrough true)
                                    21 (assoc acc :bold false)
                                    22 (assoc acc :bold false :dim false)
                                    23 (assoc acc :italic false)
                                    24 (assoc acc :underline false)
                                    25 (assoc acc :blink false)
                                    27 (assoc acc :inverse false)
                                    28 (assoc acc :hidden false)
                                    29 (assoc acc :strikethrough false)
                                    39 (assoc acc :fg nil)
                                    49 (assoc acc :bg nil)
                                    ;; default: fg 30-37/90-97, bg 40-47/100-107
                                    (cond-> acc
                                      (or (<= 30 code 37) (<= 90 code 97))
                                      (assoc :fg (str code))
                                      (or (<= 40 code 47) (<= 100 code 107))
                                      (assoc :bg (str code))))))))))))))))

(defn- ansi-process-osc8!
  "Process an OSC 8 hyperlink sequence (open/close) into the tracker state."
  [st code]
  (let [term-len (cond (clojure.string/ends-with? code "\u0007") 1
                       (clojure.string/ends-with? code "\u001b\\") 2
                       :else 1)
        body (subs code 4 (- (count code) term-len))]
    (when (and (clojure.string/starts-with? code "\u001b]8;")
               (clojure.string/starts-with? body ";"))
      (let [url (subs body 1)]
        (if (clojure.string/blank? url)
          (swap! st assoc :hyperlink nil :hyperlink-term nil)
          (swap! st assoc :hyperlink url
                 :hyperlink-term (if (clojure.string/ends-with? code "\u0007")
                                   "\u0007" "\u001b\\")))))))

(defn- ansi-process-code!
  "Process one ANSI sequence into the tracker (SGR or OSC 8 hyperlink)."
  [st code]
  (if (clojure.string/starts-with? code "\u001b[")
    (ansi-process-sgr! st code)
    (ansi-process-osc8! st code)))

(defn- ansi-codes-scan
  "All ANSI sequences in S in order, found with the hand-rolled scanner:
   str/index-of seeds each search and ansi-sequence-end consumes the
   sequence — exactly the ANSI CSI/OSC sequences the scanner accepts. Feeds
   the wrap tracker on both hosts."
  [s]
  (let [n (count s)]
    (loop [pos 0 out (transient [])]
      (if (>= pos n)
        (persistent! out)
        (let [idx (str/index-of s "\u001b" pos)]
          (if (nil? idx)
            (persistent! out)
            (if-let [end (ansi-sequence-end s idx)]
              (recur end (conj! out (subs s idx end)))
              (recur (inc idx) out))))))))

(defn- ansi-codes-scan-range
  "All ANSI sequences of S whose start index is in [i, stop), in order; a
   sequence found just before STOP may extend past it (a regex scan would
   consume it the same way). Feeds ansi-process-range! on both hosts."
  [s i stop]
  (loop [j i out (transient [])]
    (let [idx (str/index-of s "\u001b" j)]
      (if (or (nil? idx) (>= idx stop))
        (persistent! out)
        (if-let [end (ansi-sequence-end s idx)]
          (recur end (conj! out (subs s idx end)))
          (recur (inc idx) out))))))

(defn- ansi-process-text!
  "Process all ANSI sequences in TEXT into the tracker state."
  [st text]
  (when (clojure.string/includes? text "\u001b")
    (doseq [code (ansi-codes-scan text)]
      (ansi-process-code! st code))))

(defn- ansi-process-range!
  "Process ANSI sequences found in word[i, stop) into the tracker state."
  [st word i stop]
  (doseq [code (ansi-codes-scan-range word i stop)]
    (ansi-process-code! st code)))

(defn- ansi-active-codes
  "The currently active SGR attributes (and open hyperlink) as a single
   escape sequence, or \"\" when nothing is active (pi: getActiveCodes)."
  [st]
  (let [{:keys [bold dim italic underline blink inverse hidden strikethrough
                fg bg hyperlink hyperlink-term]} @st
        codes (cond-> []
                bold (conj "1")
                dim (conj "2")
                italic (conj "3")
                underline (conj "4")
                blink (conj "5")
                inverse (conj "7")
                hidden (conj "8")
                strikethrough (conj "9")
                fg (conj fg)
                bg (conj bg))
        sgr (if (seq codes) (str "\u001b[" (clojure.string/join ";" codes) "m") "")
        link (if hyperlink (str "\u001b]8;;" hyperlink hyperlink-term) "")]
    (str sgr link)))

(defn- split-pieces
  "Slice WORD every PER characters, prefixing every piece with the wrap's
   active SGR/hyperlink state and closing non-final pieces with the line-end
   reset. The shape for a run whose per-code-point width is constant: no code
   point is ever split, and every piece starts a fresh line, so it re-opens
   the state (pi: breakLongWord starts each piece with getActiveCodes()).
   [WORD] for an empty word."
  [word per st]
  (let [n (count word)]
    (if (zero? n)
      [word]
      (let [active (ansi-active-codes st)
            reset (ansi-line-end-reset st)
            pieces (mapv (fn [i] (str active (subs word i (min n (+ i per)))))
                         (range 0 n per))]
        (if (or (empty? reset) (= 1 (count pieces)))
          pieces
          (conj (mapv #(str % reset) (butlast pieces)) (peek pieces)))))))

(defn- uniform-word-width
  "Per-code-point visible width WORD has throughout when every code point is
   the same width and the word holds no ANSI code — 2 for an all-BMP-wide
   word, 1 for plain narrow BMP text (accents, Cyrillic, box drawing) — else
   nil. Both answers are one native scan: `char-width` widens exactly the
   class `bmp-wide-re` matches, and `width-special-re` (zero-width/variation
   selectors, astral) plus the control set rule out the uniform cases — so a
   caller may multiply by the code-point count. A tab is 3 columns and is not
   in the control set: `wrap-text-with-ansi` expands tabs before wrapping, so
   a word that reaches here has none."
  [word]
  (cond
    (re-matches all-bmp-wide-re word) 2
    (and (not (re-find width-special-re word))
         (not (re-find plain-control-re word))) 1))

(defn- walk-pieces
  "Slice WORD into pieces of at most MAX-WIDTH visible columns one grapheme
   cluster at a time — the fallback for a word with wide *and* narrow code
   points, an astral code point, or an embedded ANSI code. CODES? tells
   whether WORD may contain ANSI codes; when it cannot, the active state is
   read once and no per-piece code scan runs."
  [word max-width st codes?]
  (let [n (count word)
        active (when-not codes? (ansi-active-codes st))]
    (loop [i 0, pieces [], prev-w 0]
      (if (>= i n)
        (if (seq pieces) pieces [word])
        (let [active-before (or active (ansi-active-codes st))
              [stop last-w]
              (loop [j i, total 0, pw prev-w, last-w prev-w]
                (if (>= j n)
                  [j last-w]
                  (if-let [[_ clen] (and codes? (= 27 (int (nth word j)))
                                         (ansi-code-at word j))]
                    (recur (+ j clen) total pw last-w)
                    (let [{:keys [width end]} (unicode/grapheme-step word j n pw)]
                      (if (and (pos? total) (> (+ total width) max-width))
                        [j last-w]
                        (recur end (+ total width) width width))))))]
          (when codes? (ansi-process-range! st word i stop))
          (let [piece (str active-before (subs word i stop))]
            (recur stop
                   (conj pieces (if (< stop n)
                                  (str piece (ansi-line-end-reset st))
                                  piece))
                   last-w)))))))

(defn- split-long-word
  "Split WORD (longer than max-width) into pieces of at most max-width
   visible columns. Every character is preserved — long unbreakable words
   (URLs, hashes, long flags) wrap instead of being clipped (pi:
   breakLongWord). ANSI escapes are zero-width atoms kept with the piece
   that contains them; the active SGR/hyperlink state is re-emitted at the
   start of every piece so styling survives the break (pi: breakLongWord +
   AnsiCodeTracker). ST is the wrap's tracker (atom of AnsiState), updated
   with the codes seen so far.

   Three shapes need no per-code-point walk: pure ASCII (width = chars), an
   all-BMP-wide word (width = 2 x chars) and a word with nothing wider than
   one column (width = chars) — a long CJK paragraph is one unbroken word, so
   this is the difference between a per-char walk and native slicing. An
   ANSI-free word also cannot change the tracker between pieces, so the
   active state is read once. Everything else (mixed wide/narrow, astral,
   embedded codes) walks code points."
  [word max-width st]
  (cond
    ;; ASCII — no ANSI codes possible (ESC 0x1b is non-ASCII).
    ;; NOTE (jolt perf): was (re-seq (re-pattern "(?s).{1,N}") word) — a
    ;; per-call re-pattern + regex chunk (~56 µs on jolt); plain subs
    ;; slicing is ~4 µs there and ~2x faster on bb too.
    (not (re-find #"[^\u0020-\u007e]" word))
    (split-pieces word max-width st)

    ;; No code inside: the tracker cannot change, so only the cuts matter.
    (not (str/includes? word "\u001b"))
    (if-let [w (uniform-word-width word)]
      (split-pieces word
                    (max 1 (if (= 2 w) (quot max-width 2) max-width))
                    st)
      (walk-pieces word max-width st false))

    :else (walk-pieces word max-width st true)))

(defn- wrap-line-tokens
  "Split LINE into wrapping tokens: :text, :width and :whitespace?. ANSI
   escapes attach to the next visible grapheme (or the previous token at the
   end of the line), runs of spaces form whitespace tokens and other
   graphemes form word tokens."
  [line]
  (let [n (count line)
        tokens (volatile! [])
        sb (StringBuilder.)
        pending (StringBuilder.)
        kind (volatile! nil)
        flush! (fn []
                 (when (pos? (.length sb))
                   (let [text (str sb)]
                     (vswap! tokens conj
                             {:text text
                              :width (visible-width text)
                              :whitespace? (= @kind :space)})
                     (.setLength sb 0)
                     (vreset! kind nil))))]
    (loop [i 0]
      (if (>= i n)
        (do
          (let [p (str pending)]
            (when (pos? (count p))
              (cond
                (pos? (.length sb)) (.append sb p)
                (seq @tokens)
                (vswap! tokens (fn [ts] (update-in ts [(dec (count ts)) :text] str p)))
                :else (.append sb p))))
          (flush!)
          @tokens)
        (if-let [[code len] (ansi-code-at line i)]
          (do (.append pending code)
              (recur (+ i len)))
          (let [{:keys [end]} (unicode/grapheme-step line i n)
                seg (subs line i end)
                k (if (= seg " ") :space :word)]
            (when (and @kind (not= @kind k))
              (flush!))
            (when (pos? (.length pending))
              (.append sb (str pending))
              (.setLength pending 0))
            (vreset! kind k)
            (.append sb seg)
            (recur end)))))))

(defn- trim-line-end
  "Remove trailing whitespace from LINE while keeping ANSI sequences that
   follow the last non-whitespace grapheme (pi: trimEnd after wrapping)."
  [line]
  (let [n (count line)]
    (loop [i 0, cut 0]
      (if (>= i n)
        (let [suffix (subs line cut)]
          (if (str/includes? suffix "\u001b")
            (str (subs line 0 cut) (apply str (ansi-codes-scan suffix)))
            (subs line 0 cut)))
        (if-let [[_ clen] (ansi-code-at line i)]
          (recur (+ i clen) cut)
          (let [{:keys [end]} (unicode/grapheme-step line i n)
                seg (subs line i end)]
            (recur end (if (str/blank? seg) cut end))))))))

(defn- ansi-line-end-reset
  "Line-end reset for attributes that must not bleed into padding (pi:
   AnsiCodeTracker.getLineEndReset)."
  [st]
  (let [{:keys [underline strikethrough hyperlink hyperlink-term]} @st]
    (str (when underline "\u001b[24m")
         (when strikethrough "\u001b[29m")
         (when hyperlink (str "\u001b]8;;" (or hyperlink-term "\u0007"))))))

(defn- wrap-single-line
  "Wrap a single line (no internal newlines) to max-width visible columns.
   Returns a vector of lines, each without trailing newlines. ANSI escape
   codes are preserved; the active SGR/hyperlink state is re-emitted at every
   line break so wrapped continuations keep their style, and line-end resets
   stop underline/strikethrough/hyperlink styling bleeding into padding (pi:
   wrapSingleLine + AnsiCodeTracker). Long unbreakable words are broken
   across lines, never clipped. Wrapped lines fill up to MAX-WIDTH, drop
   whitespace at breaks and trim trailing whitespace."
  [line max-width]
  (if (or (empty? line) (<= max-width 0))
    [""]
    (let [clean (strip-ansi line)]
      (if (<= (visible-width-plain clean) max-width)
        [line]
        (let [tokens (wrap-line-tokens line)
              st (atom (make-ansi-state))
              result (volatile! [])
              sb (StringBuilder.)
              cur-w (volatile! 0)
              break! (fn []
                       (vswap! result conj
                               (str (trim-line-end (str sb))
                                    (ansi-line-end-reset st)))
                       (.setLength sb 0)
                       (vreset! cur-w 0))]
          (doseq [{:keys [text width whitespace?]} tokens]
            (let [lw @cur-w]
              (cond
                ;; Word wider than a line breaks across lines on its own.
                (and (not whitespace?) (> width max-width))
                (do
                  (when (pos? lw) (break!))
                  (let [pieces (split-long-word text max-width st)
                        last-p (or (last pieces) "")]
                    (doseq [p (butlast pieces)]
                      (vswap! result conj p))
                    (.setLength sb 0)
                    (.append sb last-p)
                    (vreset! cur-w (visible-width last-p))))

                ;; Whitespace that does not fit is dropped; ANSI codes it
                ;; carries stay on the line so styles close there.
                (and whitespace? (> (+ lw width) max-width))
                (let [codes (if (str/includes? text "\u001b")
                              (ansi-codes-scan text)
                              [])]
                  (ansi-process-text! st text)
                  (if (pos? lw)
                    (do
                      (doseq [code codes] (.append sb code))
                      (break!)
                      (.append sb (ansi-active-codes st)))
                    (do
                      (.setLength sb 0)
                      (.append sb (ansi-active-codes st)))))

                ;; A word that does not fit starts a new line.
                (> (+ lw width) max-width)
                (do
                  (break!)
                  (.append sb (ansi-active-codes st))
                  (.append sb text)
                  (vreset! cur-w width)
                  (ansi-process-text! st text))

                :else
                (do
                  (.append sb text)
                  (vswap! cur-w + width)
                  (ansi-process-text! st text)))))
          (let [tail (trim-line-end (str sb))]
            (cond
              (pos? (.length sb)) (conj @result tail)
              (seq @result) @result
              :else [""])))))))

(defn wrap-text-with-ansi
  "Word wrap preserving ANSI escape codes.
   First splits on newlines so each returned line is a proper display line
   without embedded newlines. This ensures background padding in parent
   components extends to full terminal width on every line.
   Tabs are expanded to 3 spaces (pi: replaceTabs) so wrapped output is
   display-ready regardless of the terminal's tab stop.
   Styles left open by a line are re-emitted on the following line so a
   styled multi-line string keeps its attributes across literal newlines
   (pi: wrapTextWithAnsi tracks the active codes across input lines).
   Internal fast path: uses visible-width-plain on already-stripped text."
  [text max-width]
  (if (or (empty? text) (<= max-width 0))
    [""]
    (let [text (clojure.string/replace text "\t" "   ")
          input-lines (clojure.string/split text #"\r\n|\r|\n")
          result (volatile! [])
          st (atom (make-ansi-state))]
      (doseq [input-line input-lines]
        (let [;; pi: prepend the active codes from previous lines so the
              ;; first wrapped line of this input line re-opens them
              prefix (if (seq @result) (ansi-active-codes st) "")
              wrapped (wrap-single-line (str prefix input-line) max-width)]
          (doseq [wl wrapped]
            (vswap! result conj wl)))
        (ansi-process-text! st input-line))
      (if (seq @result)
        @result
        [""]))))

;; ─── ANSI helpers ───────────────────────────────────────────────────────────

(defn strip-ansi-codes
  "Strip ANSI CSI/OSC sequences from S with the scanner."
  [s]
  (strip-ansi s))

(defn sgr
  ([] "\u001b[m")
  ([code] (str "\u001b[" code "m"))
  ([code & codes] (str "\u001b[" (clojure.string/join \; (cons code codes)) "m")))

(defn apply-background-to-line [line width bg-fn]
  (let [pad (max 0 (- width (visible-width line)))
        padded (str line (apply str (repeat pad \space)))]
    (if bg-fn (bg-fn padded) padded)))

;; ─── Column-based slicing ──────────────────────────────────────────────────

(defn slice-by-column
  "Extract a substring from `text` representing the visible columns
   from start-col with the given length-in-columns.
   Handles wide (CJK/emoji) characters. Expects plain text without ANSI codes.
   When strict? is true, wide characters at the boundary are excluded."
  [text start-col length & {:keys [strict?] :or {strict? false}}]
  (let [s (if (string? text) text (str text))
        n (count s)]
    (loop [i 0 col 0 result [] prev-w 0]
      (if (>= i n)
        (apply str result)
        (let [{:keys [width end]} (unicode/grapheme-step s i n prev-w)
              char-str (subs s i end)]
          (if (>= col (+ start-col length))
            (apply str result)
            (if (>= col start-col)
              (if (and strict? (> (+ col width) (+ start-col length)))
                (apply str result)
                (recur end (+ col width) (conj result char-str) width))
              (recur end (+ col width) result width))))))))

;; ─── ANSI-aware window slicing ──────────────────────────────────────────────

(defn ansi-code-at-native
  "ANSI escape starting at I as [code length] via the hand-rolled scanner.
   Accepts the ANSI CSI/OSC language; the utils test suite pins it against an
   independent regex at every index of a corpus on both hosts."
  [s i]
  (when-let [end (ansi-sequence-end s i)]
    [(subs s i end) (- end i)]))

(defn ansi-code-at
  "Return [code length] when an ANSI escape sequence starts at index I of S."
  [s i]
  (ansi-code-at-native s i))

(defn slice-with-width
  "Slice LINE's visible columns [start-col, start-col+length), ANSI-aware.
   Returns {:text str :width n}. ANSI codes before start-col are kept as
   pending and prepended to the first emitted character so styling survives
   the slice (pi: sliceWithWidth). With strict?, a wide character crossing
   the end boundary is excluded. Grapheme widths agree with visible-width
   (skin-tone modifiers after a 2-wide base measure 0)."
  [line start-col length & {:keys [strict?]}]
  (if (<= length 0)
    {:text "" :width 0}
    (let [n (count line)
          end-col (+ start-col length)
          result (StringBuilder.)
          result-width (atom 0)
          current-col (atom 0)
          pending (StringBuilder.)
          stop? (atom false)]
      (loop [i 0, prev-w 0]
        (when (and (< i n) (not @stop?))
          (if-let [[code clen] (ansi-code-at line i)]
            (do
              ;; Codes inside the window are kept; codes before it are held
              ;; pending and prepended with the first emitted character.
              (when (and (<= start-col @current-col) (< @current-col end-col))
                (.append result code))
              (when (< @current-col start-col)
                (.append pending code))
              (recur (+ i clen) prev-w))
            ;; Text run up to the next ANSI code — walk graphemes
            (let [text-end (loop [j i]
                             (if (and (< j n) (nil? (ansi-code-at line j)))
                               (recur (inc j))
                               j))
                  run (subs line i text-end)
                  next-prev-w (loop [j 0, prev-w prev-w]
                                (if (and (< j (count run)) (not @stop?))
                                  (let [{w :width next-i :end} (unicode/grapheme-step run j (count run) prev-w)
                                        col @current-col]
                                    (when (and (>= col start-col) (< col end-col)
                                               (or (not strict?) (<= (+ col w) end-col)))
                                      (let [pending-str (str pending)]
                                        (when (seq pending-str)
                                          (.append result pending-str)
                                          (.setLength pending 0)))
                                      (.append result (subs run j next-i))
                                      (swap! result-width + w))
                                    (swap! current-col + w)
                                    (when (>= (+ col w) end-col)
                                      (reset! stop? true))
                                    (recur next-i w))
                                  prev-w))]
              (recur text-end next-prev-w)))))
      {:text (str result) :width @result-width})))

;; ─── SGR style tracking (pi: AnsiCodeTracker) ──────────────────────────────

(defn- reset-sgr-state
  "Empty SGR attribute state (default terminal style)."
  []
  {:bold false :dim false :italic false :underline false
   :blink false :inverse false :hidden false :strike false
   :fg nil :bg nil})

(defn- sgr-attribute-on
  "Apply a single SGR 'on' attribute code (1,2,3,4,5,7,8,9) to STATE."
  [state c]
  (case c
    1 (assoc state :bold true)
    2 (assoc state :dim true)
    3 (assoc state :italic true)
    4 (assoc state :underline true)
    5 (assoc state :blink true)
    7 (assoc state :inverse true)
    8 (assoc state :hidden true)
    9 (assoc state :strike true)
    state))

(defn- sgr-attribute-off
  "Apply a single SGR 'off' attribute code (21-29, except 26) to STATE."
  [state c]
  (case c
    21 (assoc state :bold false)
    22 (assoc state :bold false :dim false)
    23 (assoc state :italic false)
    24 (assoc state :underline false)
    25 (assoc state :blink false)
    27 (assoc state :inverse false)
    28 (assoc state :hidden false)
    29 (assoc state :strike false)
    state))

(defn- sgr-fg-code?
  "True when C is a basic (30-37) or bright (90-97) foreground color code."
  [c]
  (or (and (>= c 30) (<= c 37))
      (and (>= c 90) (<= c 97))))

(defn- sgr-bg-code?
  "True when C is a basic (40-47) or bright (100-107) background color code."
  [c]
  (or (and (>= c 40) (<= c 47))
      (and (>= c 100) (<= c 107))))

(defn- sgr-color
  "Parse an extended color (38/48) starting at index I in PARAMS, returning
   {:code SGR-code-string-or-nil :next next-index}."
  [params i base]
  (let [n (count params)]
    (if (and (< (inc i) n) (= (nth params (inc i)) 5) (< (+ i 2) n))
      {:code (str base ";5;" (nth params (+ i 2))) :next (+ i 3)}
      (if (and (< (inc i) n) (= (nth params (inc i)) 2) (< (+ i 4) n))
        {:code (str base ";2;" (nth params (+ i 2)) ";" (nth params (+ i 3)) ";" (nth params (+ i 4)))
         :next (+ i 5)}
        {:code nil :next (inc i)}))))

(defn- apply-sgr-code
  "Apply one SGR escape (e.g. \"\\u001b[38;2;1;2;3m\") to STATE and return
   the new state (pi: AnsiCodeTracker.process)."
  [state code]
  (let [m (re-find #"\u001b\[([0-9;]*)m" code)]
    (if (not m)
      state
      (let [params (if (or (= (second m) "") (= (second m) "0"))
                     [0]
                     (mapv #(Long/parseLong %) (str/split (second m) #";")))
            n (count params)]
        (loop [state state i 0]
          (if (>= i n)
            state
            (let [c (nth params i)]
              (cond
                (= c 0) (recur (reset-sgr-state) (inc i))
                (or (= c 38) (= c 48))
                (let [base (if (= c 38) "38" "48")
                      attr (if (= c 38) :fg :bg)
                      {:keys [code next]} (sgr-color params i base)]
                  (recur (if code (assoc state attr code) state) next))
                (= c 39) (recur (assoc state :fg nil) (inc i))
                (= c 49) (recur (assoc state :bg nil) (inc i))
                (contains? #{1 2 3 4 5 7 8 9} c)
                (recur (sgr-attribute-on state c) (inc i))
                (contains? #{21 22 23 24 25 27 28 29} c)
                (recur (sgr-attribute-off state c) (inc i))
                (sgr-fg-code? c) (recur (assoc state :fg (str c)) (inc i))
                (sgr-bg-code? c) (recur (assoc state :bg (str c)) (inc i))
                :else (recur state (inc i))))))))))

(defn- active-sgr-codes
  "Minimal SGR code string reproducing STATE (pi: getActiveCodes), or \"\"
   when the default style is active."
  [state]
  (let [codes (cond-> []
                (:bold state) (conj "1")
                (:dim state) (conj "2")
                (:italic state) (conj "3")
                (:underline state) (conj "4")
                (:blink state) (conj "5")
                (:inverse state) (conj "7")
                (:hidden state) (conj "8")
                (:strike state) (conj "9")
                (:fg state) (conj (:fg state))
                (:bg state) (conj (:bg state)))]
    (if (seq codes)
      (str "\u001b[" (str/join ";" codes) "m")
      "")))

(defn sgr-state-at
  "The SGR style active at visible column COL of LINE, as a minimal SGR
   code string (\"\" for the default style). Used to inherit styling past
   an overlay region (pi: extractSegments)."
  [line col]
  (let [n (count line)]
    (loop [i 0, current-col 0, prev-w 0, state (reset-sgr-state)]
      (if (>= i n)
        (active-sgr-codes state)
        (if-let [[_ clen] (ansi-code-at line i)]
          (recur (+ i clen) current-col prev-w
                 (apply-sgr-code state (subs line i (+ i clen))))
          (let [{w :width next-i :end} (unicode/grapheme-step line i n prev-w)]
            (if (>= current-col col)
              (active-sgr-codes state)
              (recur next-i (+ current-col w) w state))))))))

(defn composite-line
  "Overlay OVERLAY-LINE onto BASE-LINE at visible column START-COL with
   OVERLAY-WIDTH and TOTAL-WIDTH (pi: compositeTuiLine). ANSI-aware: the
   base's styling is preserved before and after the overlay region, the
   overlay's own codes are kept, and the after segment inherits the base
   style active at the overlay boundary. Kitty image lines pass through
   untouched so the protocol stream is never corrupted (pi: isImageLine).
   Returns the composited line."
  [base overlay start-col overlay-width total-width]
  (if (img/is-image-line base)
    base
    (let [after-start (+ start-col overlay-width)
          base-before (slice-with-width base 0 start-col :strict? true)
          base-after (slice-with-width base after-start (- total-width after-start) :strict? true)
          overlay-slice (slice-with-width overlay 0 overlay-width :strict? true)
          before-pad (max 0 (- start-col (:width base-before)))
          overlay-pad (max 0 (- overlay-width (:width overlay-slice)))
          actual-before-w (max start-col (:width base-before))
          actual-overlay-w (max overlay-width (:width overlay-slice))
          after-target (max 0 (- total-width actual-before-w actual-overlay-w))
          after-pad (max 0 (- after-target (:width base-after)))]
      ;; The SEGMENT-RESET before the overlay region isolates it from the
      ;; base's active SGR — without it a base background (user messages,
      ;; tool boxes) bleeds into every overlay cell the overlay itself does
      ;; not style, and the overlay looks transparent (pi: compositeTuiLine
      ;; inserts SEGMENT_RESET before the overlay and before the after
      ;; segment; the reset before the after segment stops the overlay's
      ;; trailing state leaking back onto the base).
      (str (:text base-before)
           (apply str (repeat before-pad \space))
           SEGMENT-RESET
           (:text overlay-slice)
           (apply str (repeat overlay-pad \space))
           SEGMENT-RESET
           (sgr-state-at base after-start)
           (:text base-after)
           (apply str (repeat after-pad \space))))))

;; ─── Visual line truncation ────────────────────────────────────────────────

(defn osc-hyperlink
  "Wrap TEXT in an OSC 8 hyperlink to URL (pi's linkedUrl pattern —
   `\\x1b]8;;URL\\x07TEXT\\x1b]8;;\\x07`). Terminals without hyperlink
   support render TEXT unchanged; width calculations strip the sequence."
  [url text]
  (str "\u001b]8;;" url "\u0007" text "\u001b]8;;\u0007"))

(defn truncate-to-visual-lines
  "Truncate text to the last max-lines visual lines at the given width.
   Uses wrap-text-with-ansi to resolve word-wrapped lines, then takes
   the last max-lines. Returns {:visual-lines [...] :skipped-count n}
   (pi: VisualTruncateResult). Width-aware — important for long
   single-line commands or narrow terminals where a single string-line
   may wrap to multiple visual lines."
  [text max-lines width]
  (if (or (empty? text) (<= max-lines 0) (<= width 0))
    {:visual-lines [] :skipped-count 0}
    (let [visual-lines (wrap-text-with-ansi text width)
          n (count visual-lines)]
      (if (<= n max-lines)
        {:visual-lines visual-lines :skipped-count 0}
        {:visual-lines (vec (take-last max-lines visual-lines))
         :skipped-count (- n max-lines)}))))