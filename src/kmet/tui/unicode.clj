(ns kmet.tui.unicode
  "Shared Unicode classification, width, and grapheme-cluster data.
   The single source for the tables and cluster rules used by both
   kmet.tui.utils (layout width) and kmet.tui.components.editing
   (cursor movement).")

(def CJK-START 0x2E80)
(def CJK-END 0x9FFF)

(def cjk-ranges
  "CJK / East-Asian-Wide ranges as sorted [start end] data."
  [[CJK-START CJK-END] [0xAC00 0xD7AF] [0xFE30 0xFE4F] [0xFF00 0xFF60]
   [0xFFE0 0xFFE6]])

(def wide-emoji-ranges
  "Codepoints terminals render as 2-column glyphs BARE: the default-emoji-
   presentation emoji (Emoji_Presentation=Yes) plus the East Asian Wide/
   Fullwidth members of the symbol and emoji blocks (pi: rgiEmojiRegex +
   eastAsianWidth; get-east-asian-width counts ambiguous as narrow). Unicode
   15.1 emoji-data.txt + EastAsianWidth.txt. Text-presentation forms (✔ ☀ ☑
   ❤ …) are NOT here — they render narrow bare and turn 2-wide only with
   U+FE0F (see vs16-emoji-bases)."
  [[0x231A 0x231B] [0x2329 0x232A] [0x23E9 0x23EC] [0x23F0 0x23F0]
   [0x23F3 0x23F3] [0x25FD 0x25FE] [0x2614 0x2615] [0x2648 0x2653]
   [0x267F 0x267F] [0x2693 0x2693] [0x26A1 0x26A1] [0x26AA 0x26AB]
   [0x26BD 0x26BE] [0x26C4 0x26C5] [0x26CE 0x26CE] [0x26D4 0x26D4]
   [0x26EA 0x26EA] [0x26F2 0x26F3] [0x26F5 0x26F5] [0x26FA 0x26FA]
   [0x26FD 0x26FD] [0x2705 0x2705] [0x270A 0x270B] [0x2728 0x2728]
   [0x274C 0x274C] [0x274E 0x274E] [0x2753 0x2755] [0x2757 0x2757]
   [0x2795 0x2797] [0x27B0 0x27B0] [0x27BF 0x27BF] [0x2B1B 0x2B1C]
   [0x2B50 0x2B50] [0x2B55 0x2B55] [0x1F004 0x1F004] [0x1F0CF 0x1F0CF]
   [0x1F18E 0x1F18E] [0x1F191 0x1F19A] [0x1F1E6 0x1F202] [0x1F210 0x1F23B]
   [0x1F240 0x1F248] [0x1F250 0x1F251] [0x1F260 0x1F265] [0x1F300 0x1F320]
   [0x1F32D 0x1F335] [0x1F337 0x1F37C] [0x1F37E 0x1F393] [0x1F3A0 0x1F3CA]
   [0x1F3CF 0x1F3D3] [0x1F3E0 0x1F3F0] [0x1F3F4 0x1F3F4] [0x1F3F8 0x1F43E]
   [0x1F440 0x1F440] [0x1F442 0x1F4FC] [0x1F4FF 0x1F53D] [0x1F54B 0x1F54E]
   [0x1F550 0x1F567] [0x1F57A 0x1F57A] [0x1F595 0x1F596] [0x1F5A4 0x1F5A4]
   [0x1F5FB 0x1F64F] [0x1F680 0x1F6C5] [0x1F6CC 0x1F6CC] [0x1F6D0 0x1F6D2]
   [0x1F6D5 0x1F6D7] [0x1F6DC 0x1F6DF] [0x1F6EB 0x1F6EC] [0x1F6F4 0x1F6FC]
   [0x1F7E0 0x1F7EB] [0x1F7F0 0x1F7F0] [0x1F90C 0x1F93A] [0x1F93C 0x1F945]
   [0x1F947 0x1F9FF] [0x1FA70 0x1FA7C] [0x1FA80 0x1FA88] [0x1FA90 0x1FABD]
   [0x1FABF 0x1FAC5] [0x1FACE 0x1FADB] [0x1FAE0 0x1FAE8] [0x1FAF0 0x1FAF8]])

(def ^:private vs16-emoji-bases
  "Text-presentation RGI emoji bases (Emoji=Yes, Emoji_Presentation=No) that
   stay narrow bare (© ™ ✔ ☀ ☑ ❤ …) but render 2-column with U+FE0F (©️ ™️
   ✔️ ☀️ ☑️ ❤️ …, pi: RGI_Emoji qualified forms). Keycap bases (# * 0-9)
   are excluded — `grapheme-step` handles the # + FE0F + U+20E3 keycap
   sequence as one width-2 cluster."
  [[0x00A9 0x00A9] [0x00AE 0x00AE] [0x203C 0x203C] [0x2049 0x2049]
   [0x2122 0x2122] [0x2139 0x2139] [0x2194 0x2199] [0x21A9 0x21AA]
   [0x2328 0x2328] [0x23CF 0x23CF] [0x23ED 0x23EF] [0x23F1 0x23F2]
   [0x23F8 0x23FA] [0x24C2 0x24C2] [0x25AA 0x25AB] [0x25B6 0x25B6]
   [0x25C0 0x25C0] [0x25FB 0x25FC] [0x2600 0x2604] [0x260E 0x260E]
   [0x2611 0x2611] [0x2618 0x2618] [0x261D 0x261D] [0x2620 0x2620]
   [0x2622 0x2623] [0x2626 0x2626] [0x262A 0x262A] [0x262E 0x262F]
   [0x2638 0x263A] [0x2640 0x2640] [0x2642 0x2642] [0x265F 0x2660]
   [0x2663 0x2663] [0x2665 0x2666] [0x2668 0x2668] [0x267B 0x267B]
   [0x267E 0x267E] [0x2692 0x2692] [0x2694 0x2697] [0x2699 0x2699]
   [0x269B 0x269C] [0x26A0 0x26A0] [0x26A7 0x26A7] [0x26B0 0x26B1]
   [0x26C8 0x26C8] [0x26CF 0x26CF] [0x26D1 0x26D1] [0x26D3 0x26D3]
   [0x26E9 0x26E9] [0x26F0 0x26F1] [0x26F4 0x26F4] [0x26F7 0x26F9]
   [0x2702 0x2702] [0x2708 0x2709] [0x270C 0x270D] [0x270F 0x270F]
   [0x2712 0x2712] [0x2714 0x2714] [0x2716 0x2716] [0x271D 0x271D]
   [0x2721 0x2721] [0x2733 0x2734] [0x2744 0x2744] [0x2747 0x2747]
   [0x2763 0x2764] [0x27A1 0x27A1] [0x2934 0x2935] [0x2B05 0x2B07]
   [0x1F170 0x1F171] [0x1F17E 0x1F17F] [0x1F321 0x1F321] [0x1F324 0x1F32C]
   [0x1F336 0x1F336] [0x1F37D 0x1F37D] [0x1F396 0x1F397] [0x1F399 0x1F39B]
   [0x1F39E 0x1F39F] [0x1F3CB 0x1F3CE] [0x1F3D4 0x1F3DF] [0x1F3F3 0x1F3F3]
   [0x1F3F5 0x1F3F5] [0x1F3F7 0x1F3F7] [0x1F43F 0x1F43F] [0x1F441 0x1F441]
   [0x1F4FD 0x1F4FD] [0x1F549 0x1F54A] [0x1F56F 0x1F570] [0x1F573 0x1F579]
   [0x1F587 0x1F587] [0x1F58A 0x1F58D] [0x1F590 0x1F590] [0x1F5A5 0x1F5A5]
   [0x1F5A8 0x1F5A8] [0x1F5B1 0x1F5B2] [0x1F5BC 0x1F5BC] [0x1F5C2 0x1F5C4]
   [0x1F5D1 0x1F5D3] [0x1F5DC 0x1F5DE] [0x1F5E1 0x1F5E1] [0x1F5E3 0x1F5E3]
   [0x1F5E8 0x1F5E8] [0x1F5EF 0x1F5EF] [0x1F5F3 0x1F5F3] [0x1F5FA 0x1F5FA]
   [0x1F6CB 0x1F6CB] [0x1F6CD 0x1F6CF] [0x1F6E0 0x1F6E5] [0x1F6E9 0x1F6E9]
   [0x1F6F0 0x1F6F0] [0x1F6F3 0x1F6F3]])

(def ^:private text-presentation-modifier-bases
  "Text-presentation Emoji_Modifier_Base codepoints (U+261D, U+26F9,
   U+270C, U+270D, U+1F3CB, U+1F3CC, U+1F574, U+1F575, U+1F590): a directly
   following skin-tone modifier is part of the glyph, so the cluster stays
   2 columns. Default-presentation bases are in wide-emoji-ranges and
   consume their skin tone the same way."
  #{0x261D 0x26F9 0x270C 0x270D 0x1F3CB 0x1F3CC 0x1F574 0x1F575 0x1F590})

(def ^:private regional-indicator-start 0x1F1E6)
(def ^:private regional-indicator-end 0x1F1FF)
(def ^:private skin-tone-start 0x1F3FB)
(def ^:private skin-tone-end 0x1F3FF)
(def ^:private zwj-cp 0x200D)

(def zero-width-ranges
  "The explicitly zero-width format characters; `extend-ranges` plus these
   are the zero-width set `char-width` returns 0 for."
  [[0x200B 0x200F] [0x2060 0x2064] [0xFE00 0xFE0F] [0xE0100 0xE01EF]])

(def extend-ranges
  "Code points that attach to the preceding grapheme cluster
   (combining marks, joiners, variation selectors, tag characters),
   as sorted [start end] ranges, inclusive."
  [[768 878] [1155 1160] [1425 1468] [1552 1561]
   [1611 1630] [1750 1755] [1759 1763] [1767 1767]
   [1770 1772] [1840 1865] [1958 1967] [2027 2034]
   [2070 2072] [2075 2082] [2085 2086] [2089 2092]
   [2137 2138] [2200 2206] [2250 2272] [2275 2306]
   [2362 2363] [2366 2382] [2385 2390] [2402 2402]
   [2433 2434] [2494 2499] [2503 2503] [2507 2508]
   [2530 2530] [2561 2562] [2622 2625] [2631 2631]
   [2635 2636] [2672 2672] [2689 2690] [2750 2756]
   [2759 2760] [2763 2764] [2786 2786] [2810 2814]
   [2817 2818] [2878 2883] [2887 2887] [2891 2892]
   [2901 2902] [2914 2914] [3006 3009] [3014 3015]
   [3018 3020] [3072 3074] [3134 3139] [3142 3143]
   [3146 3148] [3157 3157] [3170 3170] [3201 3202]
   [3262 3267] [3270 3271] [3274 3276] [3285 3285]
   [3298 3298] [3328 3330] [3387 3387] [3390 3395]
   [3398 3399] [3402 3404] [3426 3426] [3457 3458]
   [3535 3539] [3544 3550] [3570 3570] [3636 3641]
   [3655 3661] [3764 3771] [3784 3789] [3864 3864]
   [3902 3902] [3953 3971] [3974 3974] [3981 3990]
   [3993 4027] [4139 4157] [4182 4184] [4190 4191]
   [4194 4195] [4199 4204] [4209 4211] [4226 4236]
   [4250 4252] [4352 4440] [4448 4513] [4520 4600]
   [6068 6098] [6155 6156] [6277 6277] [6432 6442]
   [6448 6458] [6679 6682] [6741 6749] [6752 6779]
   [6832 6861] [6912 6915] [6964 6979] [7019 7026]
   [7040 7041] [7073 7084] [7142 7154] [7204 7222]
   [7376 7377] [7380 7399] [7415 7416] [7616 7678]
   [8204 8204] [8400 8431] [11503 11504] [11744 11774]
   [42607 42609] [42612 42620] [42654 42654] [42736 42736]
   [43043 43046] [43136 43136] [43188 43204] [43232 43248]
   [43302 43308] [43335 43346] [43360 43387] [43392 43394]
   [43443 43455] [43561 43573] [43596 43596] [43643 43644]
   [43698 43699] [43703 43703] [43710 43710] [43755 43758]
   [43765 43765] [44003 44009] [44012 44012] [65024 65038]
   [65056 65070] [65438 65438] [65529 65530] [78896 78896]
   [78911 78912] [78919 78919] [78923 78923] [78926 78926]
   [78933 78935] [119141 119144] [119149 119153] [119163 119169]
   [119173 119178] [119210 119212] [119362 119363] [121344 121397]
   [121403 121451] [121499 121502] [121505 121518] [122880 122885]
   [122888 122903] [122907 122912] [122915 122915] [122918 122921]
   [123184 123189] [123628 123630] [124140 124142] [125136 125141]
   [125252 125257] [917536 917630] [917760 917998]])

(def ^:private zero-width-set
  "Extenders plus format characters: code points that take no column and
   attach to the preceding grapheme. Including `zero-width-ranges` completes
   endpoints such as U+200D ZWJ and U+FE0F that sit at exclusive range edges."
  (into (set (mapcat (fn [[a b]] (range a (inc b))) extend-ranges))
        (mapcat (fn [[a b]] (range a (inc b))) zero-width-ranges)))

(defn- in-ranges?
  "Binary search for CP in a sorted vector of [start end] ranges."
  [ranges cp]
  (loop [lo 0, hi (count ranges)]
    (when (< lo hi)
      (let [mid (quot (+ lo hi) 2)
            [a b] (nth ranges mid)]
        (cond
          (< cp a) (recur lo mid)
          (> cp b) (recur (inc mid) hi)
          :else true)))))

(defn- cjk? [cp]
  (in-ranges? cjk-ranges cp))

(defn- wide-emoji? [cp]
  (in-ranges? wide-emoji-ranges cp))

(defn- vs16-base? [cp]
  (in-ranges? vs16-emoji-bases cp))

(defn- extend? [cp]
  (contains? zero-width-set cp))

(defn char-width [cp]
  (cond
    (= cp 9) 3
    (< cp 32) 0
    (contains? zero-width-set cp) 0
    (or (cjk? cp) (wide-emoji? cp)) 2
    :else 1))

(defn code-point-at
  "Unicode code point at index I of S (surrogate-pair aware on UTF-16
   hosts; Jolt string elements are already code points)."
  [s i]
  (let [c (int (nth s i))]
    (if (and (>= c 0xD800) (<= c 0xDBFF) (< (inc i) (count s)))
      (let [low (int (nth s (inc i)))]
        (+ 0x10000 (* (- c 0xD800) 0x400) (- low 0xDC00)))
      c)))

(defn codepoint-len
  "Number of string elements the code point at index I of S spans."
  [s i]
  (let [c (int (nth s i))]
    (if (and (<= 0xD800 c 0xDBFF)
             (< (inc i) (count s))
             (let [l (int (nth s (inc i)))]
               (<= 0xDC00 l 0xDFFF)))
      2
      1)))

(defn- next-index [s i n]
  (when (< i n) (+ i (codepoint-len s i))))

(defn- skip-vs16
  "Index past any U+FE0F starting at I of S."
  [s i n]
  (loop [i i]
    (if (and (< i n) (= 0xFE0F (code-point-at s i)))
      (recur (next-index s i n))
      i)))

(defn- keycap-base? [cp]
  (or (<= 0x30 cp 0x39) (= cp 0x23) (= cp 0x2A)))

(defn- skin-tone? [cp]
  (and (some? cp) (<= skin-tone-start cp skin-tone-end)))

(defn- regional-indicator? [cp]
  (and (some? cp) (<= regional-indicator-start cp regional-indicator-end)))

(defn- skip-component-tail
  "Index past a ZWJ chain component's modifiers/extenders, stopping
   before the next ZWJ so the chain loop can continue."
  [s i n]
  (loop [i i]
    (if (>= i n)
      i
      (let [cp (code-point-at s i)]
        (cond
          (= cp 0xFE0F) (recur (next-index s i n))
          (skin-tone? cp) (recur (next-index s i n))
          (and (extend? cp) (not= cp zwj-cp)) (recur (next-index s i n))
          :else i)))))

(defn- skip-extenders
  [s i n]
  (loop [i i]
    (if (and (< i n) (extend? (code-point-at s i)))
      (recur (next-index s i n))
      i)))

(defn grapheme-step
  "Describe the grapheme cluster starting at index I of S (length N):
   {:width columns :end next-index}. Handles CRLF, combining/extend
   characters, regional-indicator flags, VS16, skin tones, keycaps,
   and ZWJ chains. PREV-W preserves the old skin-tone-after-wide rule
   for an unpaired modifier."
  ([s i n] (grapheme-step s i n 0))
  ([s i n prev-w]
   (let [cp (code-point-at s i)
         j (next-index s i n)
         next-cp (when (< j n) (code-point-at s j))]
     (cond
       ;; CRLF is one grapheme
       (and (= cp 0x0D) (= next-cp 0x0A))
       {:end (next-index s j n) :width 0}

       ;; Flags: two regional indicators form one width-2 cluster
       (and (regional-indicator? cp) (regional-indicator? next-cp))
       {:end (skip-extenders s (next-index s j n) n) :width 2}

       ;; Keycap sequence (# * 0-9 + optional FE0F + U+20E3)
       (and (keycap-base? cp)
            (let [k (skip-vs16 s j n)]
              (and (< k n) (= 0x20E3 (code-point-at s k)))))
       (let [k (skip-vs16 s j n)
             end (next-index s k n)]
         {:end (skip-extenders s end n) :width 2})

       :else
       (let [wide? (wide-emoji? cp)
             modifier-base? (contains? text-presentation-modifier-bases cp)
             vs16? (and (vs16-base? cp) (= 0xFE0F next-cp))
             k (if vs16? (skip-vs16 s j n) j)
             emoji-base? (or wide? modifier-base? vs16?)
             skin? (and emoji-base? (< k n)
                        (skin-tone? (code-point-at s k)))
             k (if skin? (next-index s k n) k)
             width (cond
                     vs16? 2
                     wide? 2
                     (and skin? modifier-base?) 2
                     (and (skin-tone? cp) (>= prev-w 2)) 0
                     :else (char-width cp))
             zwj-capable? (or wide? vs16?)
             k (loop [k k]
                 (if (and zwj-capable? (< k n)
                          (= zwj-cp (code-point-at s k)))
                   (let [after-zwj (next-index s k n)]
                     (if (< after-zwj n)
                       (recur (skip-component-tail
                               s (next-index s after-zwj n) n))
                       (recur after-zwj)))
                   k))]
         {:end (skip-extenders s k n) :width width})))))
