(ns kmet.tui.components.list
  "Pure list-widget mechanics shared by SelectList, SettingsList,
   FilterPanel, and app selectors: selection clamping, one-step navigation,
   viewport windowing, and item lookup.")

(defn clamp-selected
  "Clamp SELECTED into [0, max(0, n-1)]."
  [selected n]
  (min (max 0 (or selected 0)) (max 0 (dec (or n 0)))))

(defn stepped-selected
  "The selection after one navigation step of DELTA (-1 up, 1 down) from
   SELECTED among N items: wrapping (:wrap) or clamped (:clamp) at the ends.
   The stored selection is clamped to the current range first, so a stale
   index from a shrunk filter cannot escape the list."
  [nav selected delta n]
  (let [idx (clamp-selected selected n)]
    (cond
      (zero? n) 0
      (= :clamp nav) (max 0 (min (dec n) (+ idx delta)))
      :else (mod (+ idx delta) n))))

(defn select-step!
  "Apply one navigation step of DELTA (-1 up, 1 down) to the selection in
   SELECTED-ATOM among N items under NAV (:wrap, or :clamp at the ends) — the
   shared list navigation for the selectors, so a stale index and an empty
   list behave the same everywhere (both land in range). Returns nil."
  [selected-atom nav delta n]
  (swap! selected-atom #(stepped-selected nav % delta n))
  nil)

(defn index-of
  "Index of the first item satisfying PRED, or nil."
  [pred items]
  (first (keep-indexed (fn [i item] (when (pred item) i)) items)))

(defn item-at
  "The item at SELECTED in ITEMS, clamped into range; nil when ITEMS is
   empty."
  [items selected]
  (when (seq items)
    (nth (vec items) (clamp-selected selected (count items)))))

(defn visible-window
  "Return [start-idx end-idx] for a window of MAX-VISIBLE rows centred on
   SELECTED among N items."
  [selected n max-visible]
  (let [mv (max 1 (or max-visible 10))
        n (max 0 (or n 0))
        sel (clamp-selected selected n)
        start (max 0 (min (- sel (quot mv 2)) (max 0 (- n mv))))
        end (min (+ start mv) n)]
    [start end]))
