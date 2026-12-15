(ns kmet.tui.test-hiccup
  "Headless integration tests for the TUI backend and its tag/prop behavior
   (dsl.md §2, stages 2–3). Engine-level reconciliation, refs, lifecycle,
   aliases and compute semantics live in the hikap test suite; these tests
   cover the TUI tag table, prop apply plans, input/editor/list components,
   width/context, foreign component splicing and container lifecycle."
  (:require [clojure.string :as str]
            [clojure.test :as t]
            [kmet.tui.components.alt-screen-flash :as asf]
            [kmet.tui.components.cancellable-loader :as cancellable-loader]
            [kmet.tui.components.editor :as editor]
            [kmet.tui.components.expandable-text :as expandable-text]
            [kmet.tui.components.input :as input]
            [kmet.tui.components.select-list :as select-list]
            [kmet.tui.components.spinner :as spinner]
            [kmet.tui.components.settings-list :as settings-list]
            [kmet.tui.components.text :as text]
            [kmet.tui.core :as core]
            [kmet.hikap.core :as engine]
            [kmet.tui.hikap :as h]
            [kmet.hikap.component :refer [with-let]]
            [kmet.tui.macros :refer [defcomponent]]
            [kmet.tui.protocols :as protocols]
            [kmet.tui.components.stack :as stack]
            [kmet.tui.utils :as u]
            [kmet.reakt.core :as rag]
            [kmet.tui.terminal-image :as timg]))

(defn- joined [tree width]
  (str/join "\n" (h/render-lines tree width)))

;; ── basic compilation & rendering (hiccup: basic-element tests) ───────────

(t/deftest basic-element
  (t/is (str/includes? (joined [:text "hello"] 40) "hello"))
  ;; [:text value] shorthand == explicit props map
  (t/is (= (h/render-lines [:text "hi"] 40)
           (h/render-lines [:text {:text "hi"}] 40))))

(t/deftest props-override-defaults
  ;; text defaults to padding-x 1; an explicit 0 removes it
  (let [lines (mapv str/trimr
                    (h/render-lines [:text {:padding-x 0 :padding-y 0} "hi"]
                                    40))]
    (t/is (= ["hi"] lines))
    (let [padded (h/render-lines [:text "hi"] 40)]
      (t/is (= 3 (count padded)) "default padding-y 1 wraps both sides"))))

(t/deftest nested-containers-render-children
  (let [out (joined [:box {} [:text "a"] [:text "b"]] 20)]
    (t/is (str/includes? out "a"))
    (t/is (str/includes? out "b")))
  ;; three levels deep
  (t/is (str/includes?
         (joined [:container [:v-stack [:text "deep"]]] 30)
         "deep")))

;; ── child normalization (hiccup: nil / seq / string content) ─────────────

(t/deftest bare-string-children-become-text
  ;; zero-padding bare Text — distinct from the [:text] tag defaults.
  ;; containers pad lines to full width; compare trimmed.
  (t/is (= ["raw"] (mapv str/trimr (h/render-lines [:container "raw"] 10)))))

;; ── passthrough rules ────────────────────────────────────────────────────

(t/deftest stack-entry-maps-pass-through-inside-stacks
  ;; VStack/HStack accept entry maps alongside components — compile must
  ;; not touch them INSIDE a stack tag; entries arrive spliced (a map right
  ;; after the tag would be the props slot); anywhere outside a stack they
  ;; throw — a bare {:component c} has no render meaning there.
  (let [entry {:component (text/make-text "e" 0 0) :height 1}]
    (t/is (= ["e"] (mapv str/trimr
                         (h/render-lines [:v-stack (list entry)] 20))))
    (t/is (thrown-with-msg?
           Exception #"outside a stack tag"
           (h/render-lines [:container (list entry)] 10)))))

(t/deftest nil-and-missing-text-content-render-empty
  ;; hiccup coerces nil content to nothing; Text.render treats nil like
  ;; blank, and BLANK TEXT RENDERS ZERO LINES — an invisible placeholder
  ;; (padding included), not a stack of blanks.
  (t/is (= [] (h/render-lines [:text nil] 20)))
  (t/is (= [] (h/render-lines [:text {}] 20)))
  (t/is (= [] (h/render-lines [:text {} nil] 20))))

(t/deftest dynamic-border-leaf-renders-colored-rules
  ;; :color-fn as prop map or primary shorthand; the rule fills the width
  (let [marker (fn [s] (str "<b>" s "</b>"))
        lines (h/render-lines
               [:container {}
                [:dynamic-border {:color-fn marker}]
                [:text {:padding-x 0 :padding-y 0} "x"]
                [:dynamic-border marker]] 40)]
    (t/is (= 3 (count lines)))
    (t/is (= (first lines) (str "<b>" (apply str (repeat 40 "─")) "</b>")))
    (t/is (= (last lines) (first lines)))))

(t/deftest dynamic-border-default-color-fn-renders
  ;; no :color-fn → the component's own default (theme border color)
  (let [lines (h/render-lines [:container {} [:dynamic-border]] 40)]
    (t/is (= 1 (count lines)))
    (t/is (str/includes? (first lines) "─"))))

;; ── full tag coverage: every component has a tag (React parity) ─────────

(t/deftest truncated-text-tag
  ;; truncates to the width; :padding-x insets
  (let [wide (h/render-lines [:truncated-text {:padding-x 0} "abcdefghijklmnop"] 10)]
    (t/is (= 1 (count wide)))
    (t/is (= 10 (count (first wide))))
    (t/is (str/ends-with? (first wide) "...")))
  (let [primary (h/render-lines [:truncated-text "hi"] 12)]
    (t/is (str/includes? (first primary) "hi"))))

(t/deftest spinner-tag
  ;; inactive by default (invisible); active shows prefix + frame + text
  (t/is (empty? (h/render-lines [:spinner "Lazy"] 20)))
  (let [lines (h/render-lines [:spinner {:text "Work" :active true :prefix ""}] 20)]
    (t/is (= 2 (count lines)) "leading blank line (pi Loader shape)")
    (t/is (str/includes? (last lines) "Work"))))

(t/deftest input-tag
  ;; :value pre-fills; :on-submit is wired; props are live (the apply path,
  ;; tui.md §2.2) and the :ref + setter path stays valid
  (let [r (engine/ref)
        submitted (atom nil)
        on-submit (fn [v] (reset! submitted v))
        r2 (h/root (fn [_]
                     [:input {:value "abc" :on-submit on-submit :ref r}]))]
    (core/render r2 20)
    (let [i (deref r)]
      (t/is (some? i) ":ref points at the Input instance")
      (t/is (= "abc" (input/input-get-value i)) ":value pre-filled")
      (input/input-set-value! i "xyz")
      (t/is (= "xyz" (input/input-get-value i)) "setter updates the instance")
      (protocols/handle-input i "\r")
      (t/is (= "xyz" @submitted) "enter fires :on-submit with the value"))))

(t/deftest expandable-text-tag
  (let [mk (fn [expanded?] [:expandable-text {:collapsed-fn (fn [] "COLLAPSED")
                                              :expanded-fn (fn [] "EXPANDED")
                                              :expanded? expanded?}])]
    (t/is (str/includes? (str/join "\n" (h/render-lines (mk false) 30)) "COLLAPSED"))
    (t/is (str/includes? (str/join "\n" (h/render-lines (mk true) 30)) "EXPANDED"))))

(t/deftest image-tag-renders-fallback
  ;; capabilities stubbed to "no image protocol" — the fallback must not
  ;; depend on the terminal the test happens to run in
  (let [prev-caps (timg/get-capabilities)]
    (try
      (timg/set-capabilities! {:images nil :true-color true :hyperlinks false})
      (let [lines (h/render-lines [:image {:base64-data "AAA=" :mime-type "image/png"}] 40)]
        (t/is (str/includes? (str/join "\n" lines) "image/png")))
      (finally (timg/set-capabilities! prev-caps)))))

(t/deftest select-list-tag
  ;; primary :items; callbacks wired on the instance
  (let [chosen (atom nil)
        on-select (fn [item] (reset! chosen item))
        r (engine/ref)
        lines (h/render-lines
               [:select-list [{:label "one" :value 1} {:label "two" :value 2}]]
               20)
        r2 (h/root (fn [_]
                     [:select-list {:items [{:label "a" :value :a}]
                                    :on-select on-select :ref r}]))]
    (t/is (str/includes? (str/join "\n" lines) "one"))
    (core/render r2 20)
    (let [sl (deref r)]
      (t/is (some? sl))
      (protocols/handle-input sl "\r")
      (t/is (some? @chosen) "enter fires :on-select with the item"))))

(t/deftest settings-list-tag
  (let [lines (h/render-lines
               [:settings-list [{:id :a :label "A" :value "x" :values ["x" "y"]}]]
               30)]
    (t/is (str/includes? (str/join "\n" lines) "A"))))

(t/deftest editor-tag
  ;; :text pre-fills the editor
  (let [lines (h/render-lines [:editor {:text "hi there" :height 3}] 40)]
    (t/is (str/includes? (str/join "\n" lines) "hi there"))))

(t/deftest cancellable-loader-tag
  ;; default spinner is active and shows :text; a :spinner prop wins
  (let [lines (h/render-lines [:cancellable-loader {:text "Loading"}] 20)]
    (t/is (str/includes? (str/join "\n" lines) "Loading"))))

(t/deftest alt-screen-flash-tag
  ;; :request-render patches through the apply path (tui.md §2.2) — a fresh
  ;; closure per pass keeps the instance and its pending entries
  (let [r (engine/ref)
        cb (atom (fn []))
        root (h/root (fn [_] [:alt-screen-flash {:request-render @cb :ref r}]))]
    (core/render root 30)
    (let [inst (deref r)]
      (t/is (some? inst) ":ref points at the container")
      (asf/alt-screen-flash! inst "Saved!" :duration-ms 60000)
      (t/is (str/includes? (str/join "\n" (core/render root 30)) "Saved!")
            "entries render inline")
      (reset! cb (fn []))
      (t/is (str/includes? (str/join "\n" (core/render root 30)) "Saved!")
            "a fresh callback closure patches — the pending entry survives")
      (t/is (identical? inst (deref r))
            "instance kept across the prop change"))))

(t/deftest scroll-view-tag
  ;; single child rendered inside the viewport
  (let [lines (h/render-lines
               [:scroll-view {:scrollbar :always} [:text {:padding-x 0} "inner"]] 20)]
    (t/is (str/includes? (str/join "\n" lines) "inner")))
  ;; more than one child is a bug — throw loudly
  (t/is (thrown? Exception
                 (h/render-lines [:scroll-view {} [:text "a"] [:text "b"]] 10)))
  ;; child swap across reconcile passes keeps the scroll-view instance
  (let [state (atom "v1")
        r (h/root (fn [_] [:scroll-view {} [:text {:padding-x 0} @state]]))]
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "v1"))
    (reset! state "v2")
    (protocols/invalidate r)
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "v2"))))

(t/deftest stateful-leaf-identity-stable-props
  ;; a stateful host leaf keeps its instance (and state) across passes
  ;; while its props stay =-equal — a fresh closure prop would rebuild it
  (let [r (engine/ref)
        r2 (h/root (fn [_] [:select-list {:items [{:label "a" :value :a}]
                                          :ref r}]))]
    (core/render r2 20)
    (let [first (deref r)]
      (t/is (some? first))
      (core/render r2 20)
      (t/is (identical? first (deref r)) "same props → same instance"))))

;; ═══════════════════════════════════════════════════════════════════════
;; R1 — prop→state apply path (tui.md §2.2–§2.3)
;; ═══════════════════════════════════════════════════════════════════════

(t/deftest stateful-tag-props-patch-in-place
  ;; a changed prop on an :apply tag patches the live instance — identity,
  ;; state and focus survive; only a prop the tag cannot express rebuilds
  (let [iref (engine/ref)
        v (atom "a")
        root (h/root (fn [_] [:input {:ref iref :value (rag/tracked-deref v)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (engine/reset-counters!)
      (reset! v "ab")
      (core/render root 40)
      (t/is (identical? i1 (deref iref)) "live prop change patches, no rebuild")
      (t/is (= "ab" (input/input-get-value (deref iref))))
      (t/is (= 1 (:applies (engine/counters))))
      (t/is (zero? (:constructs (engine/counters))) "no fresh construction")
      ;; the patched instance remembers the new props — an equal pass is
      ;; the plain reuse fast path again
      (core/render root 40)
      (t/is (identical? i1 (deref iref)))
      (t/is (= 1 (:applies (engine/counters))) "no re-apply on unchanged props"))))

(t/deftest input-tag-focus-is-data
  ;; :focused? is the element's own emphasis flag (cursor + key
  ;; eligibility) — set on construct, patched in place when it changes,
  ;; never a rebuild trigger. Routing stays imperative (tui-set-focus).
  (let [iref (engine/ref)
        on (atom false)
        root (h/root (fn [_] [:input {:ref iref
                                      :focused? (rag/tracked-deref on)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (t/is (false? (protocols/focused i1)) "construct applies the false prop")
      (engine/reset-counters!)
      (reset! on true)
      (core/render root 40)
      (t/is (identical? i1 (deref iref)) "a focus change patches, no rebuild")
      (t/is (true? (protocols/focused i1)))
      (t/is (= 1 (:applies (engine/counters))))
      (t/is (zero? (:constructs (engine/counters))) "no fresh construction")
      ;; an unchanged prop never fights an imperative write
      (protocols/set-focused! i1 false)
      (core/render root 40)
      (t/is (false? (protocols/focused i1))
            "equal props take the reuse fast path — no re-apply"))))

(t/deftest input-tag-focus-survives-a-branch-rebuild
  ;; the reason the prop exists: a tagged input that leaves a branch is
  ;; disposed and rebuilt as a fresh instance; :focused? restores the
  ;; emphasis the rebuilt instance would otherwise lose (the host would have
  ;; to re-focus it by hand — the session selector's list⇄rename switch).
  (let [iref (engine/ref)
        mode (atom :list)
        root (h/root (fn [_]
                       (if (= :rename (rag/tracked-deref mode))
                         [:container {}
                          [:input {:ref iref :value "name" :focused? true}]]
                         [:container {}
                          [:text {:text "list"}]])))]
    (core/render root 40)
    (t/is (nil? (deref iref)) "no input in list mode")
    (engine/reset-counters!)
    (reset! mode :rename)
    (core/render root 40)
    (let [i1 (deref iref)]
      (t/is (some? i1) "rename mode constructs the input")
      (t/is (true? (protocols/focused i1)) "the rebuilt instance comes back focused")
      (t/is (= "name" (input/input-get-value i1)) "prefill rides the :value prop"))
    (reset! mode :list)
    (core/render root 40)
    (t/is (nil? (deref iref)) "leaving the branch retires it")
    (t/is (pos? (:disposals (engine/counters))) "retirement disposes the instance")))

(t/deftest input-tag-uncontrolled-text-survives-prop-change
  ;; an absent :value prop is not a write — typed text survives an
  ;; unrelated prop change (the construct-equivalent patch contract)
  (let [iref (engine/ref)
        submit (atom (fn [_]))
        root (h/root (fn [_] [:input {:ref iref
                                      :on-submit (rag/tracked-deref submit)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (protocols/handle-input i1 "hi")
      (reset! submit (fn [_] :other))
      (core/render root 40)
      (t/is (identical? i1 (deref iref)))
      (t/is (= "hi" (input/input-get-value (deref iref)))
            "no :value prop → nothing is written over the typed text"))))

(t/deftest input-tag-unchanged-value-never-clobbers-typing
  ;; the write gate on :value is the PROP change, not the props-map change:
  ;; a static :value plus typing survives an unrelated prop change, while a
  ;; real :value change is an instruction and wins (nil ⇒ the construct
  ;; default, an empty input)
  (let [iref (engine/ref)
        v (atom "abc")
        submit (atom (fn [_]))
        root (h/root (fn [_] [:input {:ref iref
                                      :value (rag/tracked-deref v)
                                      :on-submit (rag/tracked-deref submit)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (protocols/handle-input i1 "d")
      (t/is (= "abcd" (input/input-get-value i1))
            "typing continues the prefilled value (pi: setValue puts the cursor after it)")
      (reset! submit (fn [_] :other))
      (core/render root 40)
      (t/is (= "abcd" (input/input-get-value i1))
            ":value unchanged from the previous pass → no write")
      (reset! v "xyz")
      (core/render root 40)
      (t/is (= "xyz" (input/input-get-value i1))
            "a changed :value prop patches the live instance")
      (reset! v nil)
      (core/render root 40)
      (t/is (= "" (input/input-get-value i1))
            "nil ⇒ the construct default, like make-input with no value"))))

(t/deftest input-tag-on-change-fires-on-typing
  ;; :on-change has editor parity: a value-changing edit fires it with the
  ;; current value, a cursor-only move does not, and an unrelated prop pass
  ;; neither fires it nor clobbers the typed text
  (let [iref (engine/ref)
        submit (atom (fn [_]))
        seen (atom [])
        on-change (fn [v] (swap! seen conj v))
        root (h/root (fn [_] [:input {:ref iref
                                      :on-change on-change
                                      :on-submit (rag/tracked-deref submit)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (protocols/handle-input i1 "a")
      (protocols/handle-input i1 "b")
      (t/is (= ["a" "ab"] @seen) "typing fires :on-change with the value")
      (protocols/handle-input i1 "\u001b[D")
      (t/is (= ["a" "ab"] @seen) "a cursor-only move is not a change")
      (reset! submit (fn [_] :other))
      (core/render root 40)
      (t/is (= ["a" "ab"] @seen) "an unrelated prop pass fires nothing")
      (t/is (= "ab" (input/input-get-value i1)) "typed text survived")
      (protocols/handle-input i1 "c")
      (t/is (= ["a" "ab" "acb"] @seen)
            "the next edit fires with the value at the live cursor"))))

(t/deftest input-tag-cursor-prop-prefills-and-patches
  ;; :cursor is a state-carrying prop like :value: it positions the cursor
  ;; at construction (dialog prefills), a changed value patches the live
  ;; instance, and an unchanged one never clobbers a user-moved cursor
  ;; (nil = unmanaged, as at construction)
  (let [iref (engine/ref)
        cur (atom 3)
        cb (atom (fn [_]))
        root (h/root (fn [_] [:input {:ref iref
                                      :value "abcdef"
                                      :cursor (rag/tracked-deref cur)
                                      :on-change (rag/tracked-deref cb)}]))]
    (core/render root 40)
    (let [i1 (deref iref)]
      (t/is (= 3 @(:cursor-atom i1)) "constructed at the :cursor")
      (protocols/handle-input i1 "\u001b[H")
      (t/is (zero? @(:cursor-atom i1)) "home moved the live cursor")
      (reset! cb (fn [_] :other))
      (core/render root 40)
      (t/is (identical? i1 (deref iref)) "a cursor prop patches, no rebuild")
      (t/is (zero? @(:cursor-atom i1))
            "the unchanged :cursor prop did not write the live cursor")
      (reset! cur 6)
      (core/render root 40)
      (t/is (= 6 @(:cursor-atom i1)) "a changed :cursor prop patches")
      (reset! cur nil)
      (core/render root 40)
      (t/is (= 6 @(:cursor-atom i1)) "nil :cursor is unmanaged — no write"))))

(t/deftest editor-tag-unchanged-text-never-clobbers-typing
  ;; the same gate on :text: an unrelated prop change (:height) patches the
  ;; live editor without resetting what the user typed
  (let [eref (engine/ref)
        h (atom 3)
        root (h/root (fn [_] [:editor {:ref eref
                                       :text "draft"
                                       :height (rag/tracked-deref h)}]))]
    (core/render root 40)
    (let [e1 (deref eref)]
      (protocols/handle-input e1 "X")
      (t/is (= "draftX" (editor/editor-get-text e1)))
      (reset! h 5)
      (core/render root 40)
      (t/is (identical? e1 (deref eref)))
      (t/is (= "draftX" (editor/editor-get-text e1))
            "the unchanged :text prop did not clobber live typing")
      (t/is (= 5 @(:height-atom e1)) "the changed :height prop patched"))))

(t/deftest editor-tag-props-patch-in-place
  ;; :text patches =-gated; structural props (border/keybindings) have no
  ;; setters — the apply fn declines and the leaf rebuilds
  (let [eref (engine/ref)
        draft (atom "x")
        border (atom :normal)
        root (h/root (fn [_] [:editor {:ref eref
                                       :text (rag/tracked-deref draft)
                                       :border (rag/tracked-deref border)
                                       :height 3}]))]
    (core/render root 40)
    (let [e1 (deref eref)]
      (reset! draft "xy")
      (core/render root 40)
      (t/is (identical? e1 (deref eref)) "text change patches the live editor")
      (t/is (= "xy" (editor/editor-get-text (deref eref))))
      (reset! border :ascii)
      (core/render root 40)
      (t/is (not (identical? e1 (deref eref)))
            "a structural prop change rebuilds (apply declined)"))))

(t/deftest select-list-tag-props-patch-in-place
  ;; items replace without a rebuild; an unrelated prop change must not wipe
  ;; the typed filter, and an items REFRESH (the declarative patch) keeps
  ;; the filter and the selection — same question re-asked, not a wholesale
  ;; replacement (that is select-list-set-items!'s resetting default)
  (let [sref (engine/ref)
        items (atom [{:label "one"} {:label "two"}])
        on-esc (atom (fn []))
        root (h/root (fn [_] [:select-list {:ref sref
                                            :items (rag/tracked-deref items)
                                            :on-escape (rag/tracked-deref on-esc)}]))]
    (core/render root 40)
    (let [s1 (deref sref)]
      (protocols/set-focused! s1 true)
      ;; selection: move to the second row, then refresh the items
      (protocols/handle-input s1 "\u001b[B")
      (t/is (= 1 @(:selected-idx-atom s1)))
      (reset! items [{:label "one"} {:label "two"} {:label "three"}])
      (core/render root 40)
      (t/is (identical? s1 (deref sref)) "items change patches, no rebuild")
      (t/is (= 3 (count @(:items-atom s1))))
      (t/is (= 1 @(:selected-idx-atom s1))
            "the selection index survived the refresh")
      (t/is (= "two" (:label (select-list/select-list-get-selected s1))))
      ;; filter: type, then an unrelated prop change
      (protocols/handle-input s1 "t")
      (t/is (= "t" @(:filter-atom s1)) "typed filter installed")
      (reset! on-esc (fn [] :new))
      (core/render root 40)
      (t/is (identical? s1 (deref sref)))
      (t/is (= "t" @(:filter-atom s1)) "unrelated prop change kept the filter")
      (t/is (protocols/focused s1) "focus survives the patch")
      (t/is (= "three" (:label (select-list/select-list-get-selected s1)))
            "the typed filter still selects the rendered top match")
      ;; … and a refresh keeps the typed filter too
      (reset! items (conj @items {:label "tango"}))
      (core/render root 40)
      (t/is (= 4 (count @(:items-atom s1))))
      (t/is (= "t" @(:filter-atom s1)) "an items refresh kept the typed filter")
      (t/is (= "three" (:label (select-list/select-list-get-selected s1)))))))

(t/deftest select-list-set-items-default-still-resets
  ;; the imperative wholesale-replacement default is unchanged: without
  ;; :preserve-state? the query and selection reset with the new items
  (let [sl (select-list/make-select-list [{:label "one"} {:label "two"}])]
    (protocols/handle-input sl "t")
    (t/is (= "t" @(:filter-atom sl)))
    (select-list/select-list-set-items! sl [{:label "three"}])
    (t/is (= "" @(:filter-atom sl)) "the filter reset with the new items")
    (t/is (zero? @(:selected-idx-atom sl))))
  ;; …and :preserve-state? keeps the selection position
  (let [sl (select-list/make-select-list [{:label "one"} {:label "two"}])]
    (protocols/handle-input sl "\u001b[B")
    (t/is (= 1 @(:selected-idx-atom sl)))
    (select-list/select-list-set-items! sl [{:label "a"} {:label "b"} {:label "c"}]
                                        {:preserve-state? true})
    (t/is (= 1 @(:selected-idx-atom sl)) "preserve kept the selection")))

(t/deftest settings-list-tag-props-patch-in-place
  (let [gref (engine/ref)
        rows (atom [{:id :a :label "A" :value true :values [true false]}])
        search (atom false)
        root (h/root (fn [_] [:settings-list {:ref gref
                                              :items (rag/tracked-deref rows)
                                              :enable-search (rag/tracked-deref search)}]))]
    (core/render root 40)
    (let [g1 (deref gref)]
      (reset! rows [{:id :a :label "A" :value false :values [true false]}])
      (core/render root 40)
      (t/is (identical? g1 (deref gref)) "items change patches, no rebuild")
      (t/is (false? (:value (settings-list/settings-list-get-item (deref gref) :a))))
      (reset! search true)
      (core/render root 40)
      (t/is (not (identical? g1 (deref gref)))
            "enable-search is construct-time — a change rebuilds"))))

(t/deftest settings-list-items-refresh-keeps-the-search-query
  ;; an items refresh must not eat the user's query — the search box text
  ;; and the filter atom both stay (the resetting set-items! default is the
  ;; wholesale-replacement variant)
  (let [gref (engine/ref)
        rows (atom [{:id :a :label "Alpha" :value "x" :values ["x" "y"]}
                    {:id :b :label "Beta" :value "z" :values ["z" "w"]}])
        root (h/root (fn [_] [:settings-list {:ref gref
                                              :items (rag/tracked-deref rows)
                                              :enable-search true}]))]
    (core/render root 40)
    (let [g1 (deref gref)]
      (protocols/handle-input g1 "b")
      (t/is (= "b" @(:filter-atom g1)) "typed query installed")
      (reset! rows (conj @rows {:id :c :label "Beta 2" :value "q" :values ["q"]}))
      (core/render root 40)
      (t/is (identical? g1 (deref gref)) "items refresh patches, no rebuild")
      (t/is (= 3 (count @(:items-atom g1))))
      (t/is (= "b" @(:filter-atom g1)) "an items refresh kept the query")
      (t/is (= "b" (input/input-get-value @(:search-input-atom g1)))
            "the search box still shows the query the list applies"))))

(t/deftest settings-list-set-items-default-still-resets
  ;; the imperative default resets both halves of the query — the filter
  ;; atom AND the visible search box — so they cannot drift apart
  (let [sl (settings-list/make-settings-list
            [{:id :a :label "Alpha" :value "x" :values ["x"]}
             {:id :b :label "Beta" :value "z" :values ["z"]}]
            :enable-search true)]
    (protocols/handle-input sl "b")
    (settings-list/settings-list-set-items! sl [{:id :c :label "Gamma"
                                                 :value "q" :values ["q"]}])
    (t/is (= "" @(:filter-atom sl)))
    (t/is (= "" (input/input-get-value @(:search-input-atom sl))))
    (t/is (zero? @(:selected-idx-atom sl)))))

(t/deftest expandable-text-tag-props-patch-in-place
  (let [col (fn [] "collapsed")
        exp (fn [] "expanded")
        xref (engine/ref)
        open? (atom false)
        root (h/root (fn [_] [:expandable-text {:ref xref
                                                :collapsed-fn col
                                                :expanded-fn exp
                                                :expanded? (rag/tracked-deref open?)}]))]
    (core/render root 40)
    (let [x1 (deref xref)]
      (reset! open? true)
      (core/render root 40)
      (t/is (identical? x1 (deref xref)))
      (t/is (expandable-text/expandable-text-get-expanded (deref xref))))))

(t/deftest expandable-text-unchanged-expanded-never-collapses-live-state
  ;; the gate on :expanded? is the prop change; a props-map change that
  ;; leaves it alone (a :padding-x key appearing — equal to its default)
  ;; neither rebuilds nor collapses a programmatic toggle
  (let [col (fn [] "collapsed")
        exp (fn [] "expanded")
        xref (engine/ref)
        extra (atom nil)
        root (h/root (fn [_] [:expandable-text
                              (merge {:ref xref
                                      :collapsed-fn col
                                      :expanded-fn exp
                                      :expanded? false}
                                     (rag/tracked-deref extra))]))]
    (core/render root 40)
    (let [x1 (deref xref)]
      (expandable-text/expandable-text-set-expanded! x1 true)
      (reset! extra {:padding-x 0})
      (core/render root 40)
      (t/is (identical? x1 (deref xref))
            "a missing padding key equals its 0 default — no rebuild churn")
      (t/is (expandable-text/expandable-text-get-expanded (deref xref))
            "the unchanged :expanded? prop did not collapse the live state"))))

(t/deftest spinner-tag-props-patch-without-restarting-the-animation
  ;; :text patches in place — a rebuild would restart the animation clock;
  ;; :active flips start/stop; :frames has no faithful setter (the only one,
  ;; set-indicator!, switches the spinner to verbatim rendering), so a
  ;; change there rebuilds
  (let [sref (engine/ref)
        msg (atom "a")
        active (atom true)
        root (h/root (fn [_] [:spinner {:ref sref
                                        :text (rag/tracked-deref msg)
                                        :active (rag/tracked-deref active)
                                        :prefix ""}]))]
    (core/render root 30)
    (let [s1 (deref sref)
          start1 @(:start-atom s1)]
      (reset! msg "b")
      (core/render root 30)
      (t/is (identical? s1 (deref sref)))
      (t/is (= "b" @(:text-atom (deref sref))))
      (t/is (identical? start1 @(:start-atom (deref sref)))
            "the animation clock was not reset")
      (reset! active false)
      (core/render root 30)
      (t/is (identical? s1 (deref sref)))
      (t/is (false? (spinner/spinner-active? (deref sref))))
      (reset! active true)
      (core/render root 30)
      (t/is (spinner/spinner-active? (deref sref))))))

(t/deftest spinner-tag-frames-change-rebuilds
  (let [sref (engine/ref)
        frames (atom nil)
        root (h/root (fn [_] [:spinner {:ref sref :text "x" :active true
                                        :prefix ""
                                        :frames (rag/tracked-deref frames)}]))]
    (core/render root 30)
    (let [s1 (deref sref)]
      (reset! frames ["A"])
      (core/render root 30)
      (t/is (not (identical? s1 (deref sref)))
            ":frames cannot be patched faithfully — the leaf rebuilds"))))

(t/deftest cancellable-loader-tag-props-patch-in-place
  ;; :on-abort patches (the abort signal survives); a changed :spinner child
  ;; cannot be swapped — it rebuilds (and the retired loader's dispose stops
  ;; the old spinner, pi: CancellableLoader.dispose → Loader.stop)
  (let [cref (engine/ref)
        cb (atom (fn []))
        root (h/root (fn [_] [:cancellable-loader
                              {:ref cref :text "loading"
                               :on-abort (rag/tracked-deref cb)}]))]
    (core/render root 30)
    (let [c1 (deref cref)]
      (reset! cb (fn [] :other))
      (core/render root 30)
      (t/is (identical? c1 (deref cref)))
      (t/is (false? (cancellable-loader/cancellable-loader-aborted? (deref cref)))
            "the abort signal survived the patch")
      (let [sp (atom (spinner/make-spinner :text "one" :active true))
            sref (engine/ref)
            lroot (h/root (fn [_] [:cancellable-loader
                                   {:ref sref
                                    :spinner (rag/tracked-deref sp)}]))]
        (core/render lroot 30)
        (let [c2 (deref sref)
              old-spinner (:spinner c2)]
          (reset! sp (spinner/make-spinner :text "two" :active true))
          (core/render lroot 30)
          (t/is (not (identical? c2 (deref sref)))
                "a changed :spinner child rebuilds")
          (t/is (not (spinner/spinner-active? old-spinner))
                "the retired loader's dispose stopped the old spinner"))))))

(t/deftest writable-cursor-two-way-binding-through-a-body
  ;; R1+R2: a writable cursor read through a body re-renders when written
  ;; through — the write is an ordinary source change
  (let [cfg (atom {:transport :curl})
        cur (rag/writable-cursor cfg [:transport])
        root (h/root (fn [_] [:text {:padding-x 0}
                              (name (rag/tracked-deref cur))]))]
    (t/is (str/includes? (str/join "\n" (core/render root 20)) "curl"))
    (t/is (= :babashka (rag/cursor-reset! cur :babashka)))
    (t/is (str/includes? (str/join "\n" (core/render root 20)) "babashka"))))

;; ═══════════════════════════════════════════════════════════════════════
;; Stage 3 — foreign splicing, container lifecycle and TUI refs
;; ═══════════════════════════════════════════════════════════════════════

;; A FOREIGN component: constructed outside the DSL (no :dsl/meta stamp),
;; so reconcile must reuse it by identity and NEVER dispose it.
(defcomponent ForeignText [text-atom cache disposed?]
  (render [_this _width] [(str/trimr @text-atom)])
  (dispose [_this] (reset! disposed? true)))

;; ═══════════════════════════════════════════════════════════════════════
;; The unchanged-subtree skip (tui.md §2.3)
;; ═══════════════════════════════════════════════════════════════════════

(t/deftest equal-children-still-apply-container-props
  ;; the skip covers children only: a changed STRUCTURAL prop still patches
  ;; the live container in the same pass
  (let [pad (atom 1)
        r (h/root (fn [_]
                    [:box {:padding-x (rag/tracked-deref pad) :padding-y 0}
                     [:text {:padding-x 0 :padding-y 0} "hi"]]))
        before (core/render r 30)]
    (engine/reset-counters!)
    (reset! pad 2)
    (let [after (core/render r 30)]
      (t/is (not= before after) "the padding change is visible")
      (t/is (= 1 (:skips (engine/counters))) "children unchanged → skip")
      (t/is (= 1 (:applies (engine/counters))) "the prop still patched")
      (t/is (zero? (:constructs (engine/counters))) "nothing rebuilt"))))

(t/deftest skip-still-rerenders-at-a-new-width
  ;; the skip is a diff skip, never a render cache: items re-render at the
  ;; pass's width even when the tree is unchanged
  (let [r (h/root (fn [_]
                    [:text {:padding-x 0 :padding-y 0}
                     (apply str (repeat 30 "x"))]))
        narrow (core/render r 10)]
    (engine/reset-counters!)
    (let [wide (core/render r 40)]
      (t/is (= 1 (:skips (engine/counters))) "the equal tree skipped the diff")
      (t/is (not= narrow wide) "lines still reflowed at the new width"))))

(t/deftest removed-keyed-children-are-disposed-root-teardown-cascades
  (let [log (atom [])
        ids (atom [1 2])
        kid (fn [i]
              (fn [_props]
                (with-let [_ (swap! log conj [:init i])]
                  [:text {:padding-x 0 :padding-y 0} (str "k" i)]
                  (finally (swap! log conj [:dispose i])))))
        r (h/root (fn [_]
                    [:container
                     (map (fn [i] [(kid i) {:key i}]) @ids)]))]
    (core/render r 20)
    (t/is (= [[:init 1] [:init 2]] @log) "inits only, no cleanups yet")
    ;; remove id 1: its cleanup fires, id 2 untouched
    (reset! ids [2])
    (core/render r 20)
    (t/is (= [[:init 1] [:init 2] [:dispose 1]] @log))
    ;; root teardown disposes the rest through the container cascade
    (protocols/dispose r)
    (t/is (contains? (set @log) [:dispose 2]))))

(t/deftest foreign-child-survives-container-teardown
  ;; A foreign component still mounted in a DSL container must not be
  ;; disposed when the container's own dispose cascades its children: the
  ;; engine detaches container children first, disposing only owned ones.
  (let [disposed (atom false)
        foreign (map->ForeignText {:text-atom (atom "f")
                                   :cache (atom nil)
                                   :disposed? disposed})
        r (h/root (fn [_] [:container foreign]))]
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "f"))
    (protocols/dispose r)
    (t/is (false? @disposed) "foreign child left to its owner")))

(t/deftest foreign-child-survives-container-removal
  (let [disposed (atom false)
        foreign (map->ForeignText {:text-atom (atom "f")
                                   :cache (atom nil)
                                   :disposed? disposed})
        shown (atom true)
        r (h/root (fn [_] (when @shown [:container foreign])))]
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "f"))
    (reset! shown false)
    (core/render r 20)
    (t/is (false? @disposed) "removing the container must not dispose its foreign child")))

(t/deftest reified-components-pass-through-with-identity
  ;; the record splice's sibling: a hand-rolled (reify IComponent) — the
  ;; shape extension dialogs used to arrive in before CustomDialogAdapter —
  ;; splices as a foreign child instead of hitting the cannot-compile
  ;; throw. Regression: /tools crashed the render loop because
  ;; make-dock-area fed the reified wrapper through reconcile as a bare root.
  (let [disposed (atom false)
        foreign (reify protocols/IComponent
                  (render [_this _width] ["reified"])
                  (handle-input [_this _data] nil)
                  (invalidate [_this] nil)
                  (dispose [_this] (reset! disposed true)))
        shown (atom true)
        r (h/root (fn [_]
                    [:container
                     [:text "chrome"]
                     (when @shown foreign)]))]
    (t/is (identical? foreign (h/compile-element foreign))
          "compile-element preserves identity like records")
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "reified"))
    ;; same instance reused across passes while present
    (t/is (str/includes? (str/join "\n" (core/render r 20)) "reified"))
    ;; removal must NOT dispose it; teardown doesn't reach it either
    (reset! shown false)
    (core/render r 20)
    (t/is (false? @disposed) "foreign reify left to its owner")
    (protocols/dispose r)
    (t/is (false? @disposed))
    ;; dispose-tree! over a bare compiled reify must not blow up on
    ;; contains? either (a reify isn't associative)
    (h/dispose-tree! foreign)
    (t/is (false? @disposed))))

(t/deftest reified-component-as-bare-root-renders
  ;; a reify as a bare ROOT renders like a record root; [foreign] is
  ;; ELEMENT syntax ([tag ...]) — a component in the tag slot is an
  ;; invalid head, same as a record there
  (let [foreign (reify protocols/IComponent
                  (render [_this _width] ["solo"])
                  (handle-input [_this _data] nil)
                  (invalidate [_this] nil)
                  (dispose [_this] nil))]
    (t/is (= ["solo"] (mapv str/trimr (h/render-lines foreign 20))))
    (t/is (thrown-with-msg? Exception #"invalid element head"
                            (h/render-lines [foreign] 20)))
    ;; non-component scalars still throw loudly (maps have their own
    ;; bare-map-child error)
    (t/is (thrown-with-msg? Exception #"cannot compile tree node"
                            (h/render-lines :a-keyword 20)))))

(t/deftest body-sees-width-dynamic
  (let [r (h/root (fn [_] [:text {:padding-x 0} (str "w" h/*width*)]))]
    (t/is (str/includes? (str/join "\n" (core/render r 30)) "w30"))))

;; ═══════════════════════════════════════════════════════════════════════
;; Container/stack prop patches and TUI edge cases
;; ═══════════════════════════════════════════════════════════════════════

(t/deftest stack-entry-opts-update-inner-identity-preserved
  ;; entry maps are rebuilt per pass (fresh opts), the INNER component is
  ;; matched by identity and reused — grow/shrink changes land without
  ;; tearing the widget down
  (let [inner (text/make-text "row" 0 0)
        grow (atom 1)
        r (h/root (fn [_]
                    [:v-stack (list {:component inner :grow @grow})]))]
    (core/render r 20)
    (let [vs (:c (first @(:kids r)))
          e1 (first @(:entries-atom vs))]
      (t/is (= 1 (:grow e1)) "initial opts installed")
      (reset! grow 4)
      (core/render r 20)
      (let [e2 (first @(:entries-atom vs))]
        (t/is (= 4 (:grow e2)) "updated opts installed")
        (t/is (identical? (stack/entry-component e1)
                          (stack/entry-component e2))
              "inner survived the opts change")))))

(t/deftest container-structural-props-are-live
  ;; the §4 props/state migration via the apply path: a changed structural
  ;; prop patches the container in place — the instance (and its children's
  ;; state) survives AND the layout follows, instead of being ignored
  (let [px (atom 1)
        bref (engine/ref)
        tref (engine/ref)
        root (h/root (fn [_]
                       [:box {:key :b :ref bref :padding-x (rag/tracked-deref px)}
                        [:text {:padding-x 0 :padding-y 0 :ref tref} "hi"]]))]
    (core/render root 20)
    (let [box1 (deref bref)
          txt1 (deref tref)]
      (reset! px 3)
      (core/render root 20)
      (t/is (identical? box1 (deref bref))
            "structural prop change keeps the container instance")
      (t/is (identical? txt1 (deref tref)) "children survive — no rebuild")
      (let [lines (mapv str/trimr (core/render root 20))]
        (t/is (some #(= "   hi" %) lines)
              "the changed padding took effect in the layout")))))

(t/deftest stack-gap-and-align-are-live
  ;; the same migration on the stacks: :gap / :align patch in place
  (let [gap (atom 0)
        vref (engine/ref)
        vroot (h/root (fn [_] [:v-stack {:ref vref :gap (rag/tracked-deref gap)}
                               [:text {:padding-x 0 :padding-y 0} "a"]
                               [:text {:padding-x 0 :padding-y 0} "b"]]))]
    (core/render vroot 10)
    (let [vs (deref vref)]
      (t/is (= 2 (count (core/render vroot 10))))
      (reset! gap 2)
      (core/render vroot 10)
      (t/is (identical? vs (deref vref)))
      (t/is (= 4 (count (core/render vroot 10)))
            "the changed gap took effect")))
  (let [align (atom :stretch)
        hroot (h/root (fn [_] [:h-stack {:gap 1 :align (rag/tracked-deref align)}
                               [:text {:padding-x 0 :padding-y 0} "a"]
                               [:text {:padding-x 0 :padding-y 0} "b\nb2"]]))]
    ;; HStack isolates each child region with SEGMENT-RESETs (composite-line)
    (t/is (= ["a   b     " "    b2    "]
             (mapv u/strip-ansi-codes (core/render hroot 10))))
    (reset! align :end)
    (t/is (= ["    b     " "a   b2    "]
             (mapv u/strip-ansi-codes (core/render hroot 10)))
          "the changed align re-laid the row")))

(t/deftest scroll-view-props-are-live
  ;; every :scroll-view prop patches through its setter — the instance and
  ;; its child survive, the behavior follows
  (let [sref (engine/ref)
        follow (atom true)
        sb (atom :hidden)
        delay (atom 1000)
        root (h/root (fn [_] [:scroll-view {:ref sref
                                            :follow-end (rag/tracked-deref follow)
                                            :scrollbar (rag/tracked-deref sb)
                                            :scrollbar-hide-delay-ms (rag/tracked-deref delay)}
                              [:text {:padding-x 0 :padding-y 0} "x"]]))]
    (core/render root 10)
    (let [sv (deref sref)]
      (t/is (true? @(:follow-end?-atom sv)))
      (t/is (= :hidden @(:scrollbar-atom sv)))
      (reset! follow false)
      (reset! sb :always)
      (reset! delay 250)
      (core/render root 10)
      (t/is (identical? sv (deref sref)) "props patch, no rebuild")
      (t/is (false? @(:follow-end?-atom sv)))
      (t/is (= :always @(:scrollbar-atom sv)))
      (t/is (= 250 @(:scrollbar-hide-delay-ms-atom sv))))))

(t/deftest scroll-view-tag-follow-end-false-is-honored
  ;; pre-existing bug: the ctor's (or follow-end true) coerced an explicit
  ;; false back to true — the shared prop resolver keys off the prop's
  ;; presence instead
  (let [sref (engine/ref)
        root (h/root (fn [_] [:scroll-view {:ref sref :follow-end false}
                              [:text {:padding-x 0 :padding-y 0} "x"]]))]
    (core/render root 10)
    (t/is (false? @(:follow-end?-atom (deref sref))))))

;; ── stage-3 review fixes ──────────────────────────────────────────────────

(t/deftest entry-map-first-child-is-child-not-props
  ;; {:component c} in the first slot is a stack ENTRY, not a props map —
  ;; consuming it as props silently dropped the child it wraps
  (let [inner (text/make-text "INNER" 0 0)]
    (t/is (str/includes? (joined [:v-stack {:component inner}] 20) "INNER")
          "entry map without a props map still mounts its component")
    (t/is (thrown? Throwable
                   (joined [:box {:component (text/make-text "X" 0 0)}] 20))
          "entry map outside a stack tag still throws loudly")))

(t/deftest width-change-invalidates-idle-wrappers
  ;; *width* shapes output but is not a tracked dep — a resize must force
  ;; one re-derive of an idle reaction, which then re-caches (track!'s
  ;; per-width cache contract, one level up)
  (let [st (atom "S")
        r (h/root (fn [_]
                    [:text {:padding-x 0}
                     (str (rag/tracked-deref st) "/w" h/*width*)]))]
    (core/render r 20)
    (engine/reset-counters!)
    (t/is (str/includes? (str/join "\n" (core/render r 60)) "S/w60")
          "resize alone re-derives the body at the new width")
    (t/is (= 1 (:bodies-run (engine/counters))) "exactly one forced run")
    (core/render r 60)
    (t/is (= 1 (:bodies-run (engine/counters))) "same width stays memoized")
    (reset! st "T")
    (t/is (str/includes? (str/join "\n" (core/render r 60)) "T/w60"))
    (t/is (= 2 (:bodies-run (engine/counters))) "dep change still re-derives")))