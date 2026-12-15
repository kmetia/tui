(ns kmet.tui.hikap
  "TUI backend for the generic hiccup engine (kmet.hikap.core): the entry
   points bound to the TUI backend — compile-element/compile-tree/root,
   reconcile!, materialize-ref!, and the headless render-lines surface —
   plus what the engine takes from this backend: the closed host tag
   table, the width-bound render context (*width*/*comp*), and the
   IComponent protocol extension for the engine's ComponentFn.

   Backend-independent engine surface stays in kmet.hikap.core and is
   required directly: ref handles (kmet.hikap.core/ref), derived refs
   (kmet.hikap.core/compute), counters. This namespace forwards nothing."
  (:refer-clojure :exclude [ref])
  (:require
   [kmet.hikap.core :as engine]
   [kmet.tui.components.alt-screen-flash :as alt-screen-flash]
   [kmet.tui.components.box :as box]
   [kmet.tui.components.cancellable-loader :as cancellable-loader]
   [kmet.tui.components.container :as container]
   [kmet.tui.components.dynamic-border :as dynamic-border]
   [kmet.tui.components.editor :as editor]
   [kmet.tui.components.expandable-text :as expandable-text]
   [kmet.tui.components.h-stack :as h-stack]
   [kmet.tui.components.image :as image]
   [kmet.tui.components.input :as input]
   [kmet.tui.components.markdown :as markdown]
   [kmet.tui.components.scroll-view :as scroll-view]
   [kmet.tui.components.select-list :as select-list]
   [kmet.tui.components.settings-list :as settings-list]
   [kmet.tui.components.spacer :as spacer]
   [kmet.tui.components.spinner :as spinner]
   [kmet.tui.components.stack :as stack]
   [kmet.tui.components.text :as text]
   [kmet.tui.components.truncated-text :as truncated-text]
   [kmet.tui.components.v-stack :as v-stack]
   [kmet.tui.fuzzy :as fuzzy]
   [kmet.tui.protocols :as protocols]))

;; ═══════════════════════════════════════════════════════════════════════════
;; Dynamics — the TUI render context (tui.md §2.5)
;; ═══════════════════════════════════════════════════════════════════════════

(def ^:dynamic *width*
  "The current render-pass width, bound around ComponentFn bodies — for
  status bars/dialog headers that must truncate at the real width. Read
  only; nil outside a component render.")

(def ^:dynamic *comp*
  "The ComponentFn whose body is running. nil outside one.")
(defn- scroll-view-props
  "Resolve :scroll-view props exactly as construction does — an ABSENT key
   takes the default, so :follow-end can be declared false (the old
   (or follow-end true) coerced an explicit false back to true). The ctor
   and the tag's :apply path share this, so a patch compares and coerces
   identically."
  [{:keys [follow-end primary overscroll scrollbar scrollbar-style
           scrollbar-hide-delay-ms] :as props}]
  {:follow-end (if (contains? props :follow-end) (boolean follow-end) true)
   :primary (boolean primary)
   :overscroll (or overscroll :chain)
   :scrollbar (or scrollbar :hidden)
   :scrollbar-style (or scrollbar-style scroll-view/default-scrollbar-style)
   :scrollbar-hide-delay-ms (or scrollbar-hide-delay-ms 1000)})

(defn- prop-changed?
  "True when PROP's value (coerced by COERCE, default identity) differs
   between PREV and PROPS."
  ([k prev props] (prop-changed? k prev props identity))
  ([k prev props coerce]
   (not= (coerce (get prev k)) (coerce (get props k)))))

(defn- same-props?
  "True when every [prop coerce] in SPECS has the same coerced value in
   PREV and PROPS."
  [prev props specs]
  (every? (fn [[k coerce]] (not (prop-changed? k prev props coerce))) specs))

(defn- patch-props!
  "Apply [prop coerce setter] specs whose coerced value changed."
  [component prev props specs]
  (doseq [[k coerce setter] specs]
    (let [new-value (coerce (get props k))]
      (when (not= (coerce (get prev k)) new-value)
        (setter component new-value)))))

(defn- set-props!
  "Apply [prop coerce setter] specs unconditionally."
  [component props specs]
  (doseq [[k coerce setter] specs]
    (setter component (coerce (get props k)))))

(defn- prop-updater
  "Build a tag :apply fn from a declarative prop plan.

   PLAN keys:
     :resolve — optional (fn [props] -> props) applied to both sides first
     :rebuild — [[prop coerce] ...] return false when any coerced prop changed
     :patch   — [[prop coerce setter] ...] call setter only when it changed
     :always  — [[prop coerce setter] ...] call setter on every pass
     :custom  — optional (fn [component prev props]) for state writethrough
                gates, run after the rebuild check and before :patch/:always"
  [{:keys [resolve rebuild patch always custom]}]
  (let [resolve (or resolve identity)]
    (fn [component prev props]
      (let [prev (resolve prev)
            props (resolve props)]
        (if (same-props? prev props rebuild)
          (do
            (when custom (custom component prev props))
            (patch-props! component prev props patch)
            (set-props! component props always)
            true)
          false)))))

(def ^:private tags
  {:text      {:ctor (fn [{:keys [text padding-x padding-y bg-fn]}]
                       (text/make-text text
                                       (or padding-x 1)
                                       (or padding-y 1)
                                       bg-fn))
               :primary :text}
   :markdown  {:ctor (fn [{:keys [text theme padding-x default-style transform border]}]
                       (markdown/make-markdown text
                                               :theme theme
                                               :padding-x (or padding-x 1)
                                               :default-style default-style
                                               :transform transform
                                               :border border))
               :primary :text}
   :spacer    {:ctor (fn [{:keys [lines]}] (spacer/make-spacer (or lines 1)))}
   :dynamic-border {:ctor (fn [{:keys [color-fn border]}]
                            (dynamic-border/make-dynamic-border color-fn border))
                    :primary :color-fn}
   :truncated-text {:ctor (fn [{:keys [text padding-x padding-y]}]
                            (truncated-text/make-truncated-text text
                                                                :padding-x (or padding-x 0)
                                                                :padding-y (or padding-y 0)))
                    :primary :text}
   :spinner      {:ctor (fn [{:keys [text active prefix frames interval-ms
                                     spinner-color-fn message-color-fn]}]
                          (spinner/make-spinner :text (or text "")
                                                :active (boolean active)
                                                :prefix (or prefix "  ")
                                                :frames (or frames spinner/default-frames)
                                                :interval-ms (or interval-ms spinner/default-interval-ms)
                                                :spinner-color-fn spinner-color-fn
                                                :message-color-fn message-color-fn))
                  :primary :text
                  ;; frames/interval have no faithful setter (the only one,
                  ;; set-indicator!, switches the spinner to verbatim rendering
                  ;; and drops the color fn) — a change there rebuilds. The
                  ;; animation timer is left alone unless :active flips.
                  :apply
                  (prop-updater
                   {:rebuild [[:frames #(or % spinner/default-frames)]
                              [:interval-ms #(or % spinner/default-interval-ms)]]
                    :patch
                    [[:active boolean
                      (fn [s active?]
                        (if active?
                          (spinner/spinner-start! s)
                          (spinner/spinner-stop! s)))]
                     [:text #(or % "") spinner/spinner-set-text!]
                     [:prefix #(or % "  ") spinner/spinner-set-prefix!]
                     [:spinner-color-fn identity
                      spinner/spinner-set-spinner-color-fn!]
                     [:message-color-fn identity
                      spinner/spinner-set-message-color-fn!]]})}
   :input        {:ctor (fn [{:keys [value cursor focused? on-submit on-escape on-change]}]
                          (let [i (input/make-input)]
                            (when value (input/input-set-value! i value))
                            (when (some? cursor) (input/input-set-cursor! i cursor))
                            (when (some? focused?) (protocols/set-focused! i (boolean focused?)))
                            (when on-submit (input/input-set-on-submit! i on-submit))
                            (when on-escape (input/input-set-on-escape! i on-escape))
                            (when on-change (input/input-set-on-change! i on-change))
                            i))
                  :primary :value
                  ;; :value and :cursor write through only when IT changed
                  ;; and the new value differs from live state, so typing survives
                  ;; unrelated prop changes. Callbacks always apply.
                  :apply
                  (prop-updater
                   {:custom
                    (fn [i prev props]
                      (when (prop-changed? :value prev props)
                        (let [v (or (:value props) "")]
                          (when (not= v (input/input-get-value i))
                            (input/input-set-value! i v)))))
                    :patch
                    [[:cursor identity
                      (fn [i v] (when (some? v) (input/input-set-cursor! i v)))]
                     ;; :focused? is element emphasis, not input routing; write
                     ;; only when it changes so imperative focus is not fought.
                     [:focused? identity
                      (fn [i v] (protocols/set-focused! i (boolean v)))]]
                    :always
                    [[:on-submit identity input/input-set-on-submit!]
                     [:on-escape identity input/input-set-on-escape!]
                     [:on-change identity input/input-set-on-change!]]})}
   :expandable-text {:ctor (fn [{:keys [collapsed-fn expanded-fn
                                        expanded? padding-x padding-y]}]
                             (expandable-text/make-expandable-text
                              collapsed-fn expanded-fn
                              :expanded? (boolean expanded?)
                              :padding-x (or padding-x 0)
                              :padding-y (or padding-y 0)))
                     ;; content fns are baked into the inner Text at
                     ;; construction; a padding/fn change rebuilds (compared
                     ;; in constructed form, so missing padding equals 0).
                     :apply
                     (prop-updater
                      {:rebuild [[:collapsed-fn identity]
                                 [:expanded-fn identity]
                                 [:padding-x #(or % 0)]
                                 [:padding-y #(or % 0)]]
                       :patch [[:expanded? identity
                                (fn [et v]
                                  (expandable-text/expandable-text-set-expanded!
                                   et (boolean v)))]]})}
   :image        {:ctor (fn [{:keys [base64-data mime-type theme
                                     max-width-cells max-height-cells
                                     filename image-id]}]
                          (image/make-image base64-data mime-type theme
                                            :max-width-cells max-width-cells
                                            :max-height-cells max-height-cells
                                            :filename filename
                                            :image-id image-id))}
   :select-list  {:ctor (fn [{:keys [items height theme header no-match-text
                                     min-primary-column-width
                                     max-primary-column-width truncate-primary
                                     on-select on-escape on-selection-change
                                     on-key]}]
                          (select-list/make-select-list
                           (or items [])
                           :height (or height 10)
                           :theme (or theme select-list/default-theme)
                           :header header
                           :no-match-text (or no-match-text "  No matching commands")
                           :min-primary-column-width min-primary-column-width
                           :max-primary-column-width max-primary-column-width
                           :truncate-primary truncate-primary
                           :on-select on-select
                           :on-escape on-escape
                           :on-selection-change on-selection-change
                           :on-key on-key))
                  :primary :items
                  ;; items patch only on a real change, PRESERVING the filter
                  ;; and selection: an items refresh is the same question re-asked.
                  :apply
                  (prop-updater
                   {:custom
                    (fn [sl prev props]
                      (when (prop-changed? :items prev props)
                        (select-list/select-list-set-items!
                         sl (or (:items props) [])
                         {:preserve-state? true}))
                      (select-list/select-list-set-column-bounds!
                       sl (:min-primary-column-width props)
                       (:max-primary-column-width props)))
                    :always
                    [[:height #(or % 10) select-list/select-list-set-height!]
                     [:theme #(or % select-list/default-theme)
                      select-list/select-list-set-theme!]
                     [:header identity select-list/select-list-set-header!]
                     [:no-match-text #(or % "  No matching commands")
                      select-list/select-list-set-no-match-text!]
                     [:truncate-primary identity
                      select-list/select-list-set-truncate-primary!]
                     [:on-select identity select-list/select-list-set-on-select!]
                     [:on-escape identity select-list/select-list-set-on-escape!]
                     [:on-selection-change identity
                      select-list/select-list-set-on-selection-change!]
                     [:on-key identity select-list/select-list-set-on-key!]]})}
   :settings-list {:ctor (fn [{:keys [items theme on-change on-escape
                                      enable-search max-visible
                                      max-description-lines]}]
                           (let [sl (settings-list/make-settings-list
                                     (or items [])
                                     :theme (or theme settings-list/default-theme)
                                     :on-change on-change
                                     :enable-search (boolean enable-search)
                                     :max-visible (or max-visible 10)
                                     :max-description-lines max-description-lines)]
                             (when on-escape
                               (settings-list/settings-list-set-on-escape! sl
                                                                           on-escape))
                             sl))
                   :primary :items
                   ;; the search input is built at construction
                   ;; (enable-search) — toggling it rebuilds.
                   :apply
                   (prop-updater
                    {:rebuild [[:enable-search boolean]]
                     ;; items patch only on a real change (nil ⇒ []),
                     ;; preserving the query and selection.
                     :custom
                     (fn [sl prev props]
                       (when (prop-changed? :items prev props)
                         (settings-list/settings-list-set-items!
                          sl (or (:items props) [])
                          {:preserve-state? true})))
                     :always
                     [[:theme #(or % settings-list/default-theme)
                       settings-list/settings-list-set-theme!]
                      [:on-change identity settings-list/settings-list-set-on-change!]
                      [:on-escape identity settings-list/settings-list-set-on-escape!]
                      [:max-visible #(or % 10)
                       settings-list/settings-list-set-max-visible!]
                      [:max-description-lines identity
                       settings-list/settings-list-set-max-description-lines!]]})}
   :editor       {:ctor (fn [{:keys [text height padding-x border-fn border
                                     keybindings terminal-rows
                                     on-submit on-change]}]
                          (let [ed (editor/make-editor :height (or height 12)
                                                       :padding-x (or padding-x 0)
                                                       :border-fn border-fn
                                                       :border border
                                                       :keybindings keybindings
                                                       :terminal-rows terminal-rows)]
                            (when text (editor/editor-set-text! ed text))
                            (when on-submit (editor/editor-set-on-submit! ed on-submit))
                            (when on-change (editor/editor-set-on-change! ed on-change))
                            ed))
                  :primary :text
                  ;; structural props have no setters — a change rebuilds.
                  :apply
                  (prop-updater
                   {:rebuild [[:border #(or % :normal)]
                              [:border-fn identity]
                              [:keybindings identity]]
                    ;; :text writes only when IT changed and differs from live
                    ;; text: set-text! at equal text resets scroll/undo.
                    :custom
                    (fn [ed prev props]
                      (when (prop-changed? :text prev props)
                        (let [t (or (:text props) "")]
                          (when (not= t (editor/editor-get-text ed))
                            (editor/editor-set-text! ed t)))))
                    :always
                    [[:height #(or % 12) editor/editor-set-height!]
                     [:padding-x #(or % 0) editor/editor-set-padding-x!]
                     [:terminal-rows identity editor/editor-set-terminal-rows!]
                     [:on-submit identity editor/editor-set-on-submit!]
                     [:on-change identity editor/editor-set-on-change!]]})}
   :cancellable-loader {:ctor (fn [{:keys [spinner on-abort text]}]
                                (cancellable-loader/make-cancellable-loader
                                 :spinner (or spinner
                                              (spinner/make-spinner :text text
                                                                    :active true))
                                 :on-abort on-abort))
                        :apply
                        (prop-updater
                         ;; a changed :spinner prop is a child swap with no
                         ;; setter owner, so it rebuilds.
                         {:rebuild [[:spinner identity]]
                          ;; :text feeds the DEFAULT spinner at construction —
                          ;; with a :spinner prop it is ignored, as in the ctor.
                          :custom
                          (fn [cl prev props]
                            (when (and (nil? (:spinner props))
                                       (prop-changed? :text prev props #(or % "")))
                              (spinner/spinner-set-text!
                               (:spinner cl) (or (:text props) ""))))
                          :patch
                          [[:on-abort identity
                            cancellable-loader/cancellable-loader-set-on-abort!]]})}
   :alt-screen-flash
   {:ctor (fn [{:keys [request-render]}]
            (alt-screen-flash/make-alt-screen-flash request-render))
    :primary :request-render
    ;; the callback is configuration, not state: patch it through the
    ;; setter so pending entries (and their expiry timers) survive.
    :apply (prop-updater
            {:patch [[:request-render identity
                      alt-screen-flash/alt-screen-flash-set-request-render!]]})}
   :box       {:ctor (fn [{:keys [padding-x padding-y bg-fn]}]
                       (box/make-box
                        (or padding-x 1) (or padding-y 1) bg-fn))
               ;; container :apply is TOTAL — every prop has a setter, so
               ;; the subtree is never rebuilt over a prop change (children
               ;; keep their state). Props coerce like the ctor.
               :apply (prop-updater
                       {:patch [[:padding-x #(or % 1) box/box-set-padding-x!]
                                [:padding-y #(or % 1) box/box-set-padding-y!]
                                [:bg-fn identity box/box-set-bg-fn]]})
               :lens {:get (fn [c] (vec @(:children c)))
                      :put (fn [c items] (reset! (:children c) (mapv :c items)))}}
   :container {:ctor (fn [_props] (container/make-container []))
               :lens {:get (fn [c] (vec @(:children c)))
                      :put (fn [c items] (reset! (:children c) (mapv :c items)))}}
   :v-stack   {:ctor (fn [{:keys [gap]}]
                       (v-stack/make-v-stack [] :gap (or gap 0)))
               ;; :entries? — children of this tag may be stack entry maps
               :entries? true
               ;; total, like :box — v-stack-set-gap! normalizes as the ctor does
               :apply (prop-updater
                       {:patch [[:gap #(or % 0) v-stack/v-stack-set-gap!]]})
               :lens {:get (fn [c] (vec @(:entries-atom c)))
                      :put (fn [c items]
                             (reset! (:entries-atom c)
                                     (mapv #(or (:item %) (:c %)) items)))}}
   :h-stack   {:ctor (fn [{:keys [gap align]}]
                       (h-stack/make-h-stack []
                                             :gap (or gap 0)
                                             :align (or align :stretch)))
               :entries? true
               ;; total — the setters normalize as the ctor does
               :apply (prop-updater
                       {:patch [[:gap #(or % 0) h-stack/h-stack-set-gap!]
                                [:align #(or % :stretch) h-stack/h-stack-set-align!]]})
               :lens {:get (fn [c] (vec @(:entries-atom c)))
                      :put (fn [c items]
                             (reset! (:entries-atom c)
                                     (mapv #(or (:item %) (:c %)) items)))}}
   ;; Single-child container — the lens keeps exactly one child; more than
   ;; one throws loudly (a scroll view over several roots is a bug, not a
   ;; layout).
   :scroll-view {:ctor (fn [props]
                         (let [{:keys [follow-end primary overscroll scrollbar
                                       scrollbar-style scrollbar-hide-delay-ms]}
                               (scroll-view-props props)]
                           (scroll-view/make-scroll-view
                            nil
                            :follow-end follow-end
                            :primary primary
                            :overscroll overscroll
                            :scrollbar scrollbar
                            :scrollbar-style scrollbar-style
                            :scrollbar-hide-delay-ms scrollbar-hide-delay-ms)))
                 ;; total — every prop has a setter that coerces like
                 ;; the ctor (both sides through scroll-view-props).
                 :apply (prop-updater
                         {:resolve scroll-view-props
                          :patch
                          [[:follow-end identity
                            scroll-view/scroll-view-set-follow-end!]
                           [:primary identity
                            scroll-view/scroll-view-set-primary!]
                           [:overscroll identity
                            scroll-view/scroll-view-set-overscroll!]
                           [:scrollbar identity scroll-view/set-scrollbar!]
                           [:scrollbar-style identity
                            scroll-view/scroll-view-set-scrollbar-style!]
                           [:scrollbar-hide-delay-ms identity
                            scroll-view/scroll-view-set-scrollbar-hide-delay-ms!]]})
                 :lens {:get (fn [c] (if-let [ch @(:child-atom c)] [ch] []))
                        :put (fn [c items]
                               (when (> (count items) 1)
                                 (throw (ex-info
                                         ":scroll-view takes exactly one child"
                                         {:count (count items)})))
                               (reset! (:child-atom c)
                                       (when (seq items) (:c (first items)))))}}})

;; ═══════════════════════════════════════════════════════════════════════════
;; The backend map
;; ═══════════════════════════════════════════════════════════════════════════

(defn- mounted-component?
  "A non-record object that plausibly dispatches as an IComponent — a
  reified or deftype'd component spliced into a tree by host code (the
  ui-custom dialog wrapper, widget factories). Best-effort by necessity:
  bb's satisfies? can return false for reifies created in other
  evaluation contexts even though method dispatch works on them (the
  documented SCI gotcha), and the protocol method table misses those
  too — so both signals are OR-ed and anything slipping past still
  fails LOUDLY in the engine instead of corrupting a render pass."
  [node]
  (try
    (or (satisfies? protocols/IComponent node)
        (contains? (methods protocols/render) (class node)))
    (catch Exception _ false)))

(defn- nearest-of
  "Best fuzzy match for NAME among keyword CANDIDATES, for did-you-mean
   (lower score is a better match)."
  [name candidates]
  (->> candidates
       (keep (fn [t]
               (let [{:keys [matches score]}
                     (fuzzy/fuzzy-match name (subs (str t) 1))]
                 (when matches [score t]))))
       (sort-by first)
       first
       second))

(defn- did-you-mean
  "The backend's did-you-mean hook: nearest tag when one is close enough."
  [name candidates]
  (if-some [near (nearest-of name candidates)]
    (str " Did you mean " near "?")
    ""))

(def tui-backend
  "The TUI host backend for kmet.hikap.core: tag table, width-bound
   context, line rendering through protocols/IComponent."
  {:name :tui
   :tags tags
   :text-leaf (fn [text _props] (text/make-text text 0 0))
   :component? mounted-component?
   :entry-component stack/entry-component
   :dispose! protocols/dispose-component!
   :render-items (fn [items ctx] (protocols/render-all items ctx :c))
   :render (fn [c ctx] (vec (protocols/render c ctx)))
   :render-all (fn [components ctx] (protocols/render-all components ctx))
   :bind-context (fn [component ctx thunk]
                   (binding [*width* ctx *comp* component] (thunk)))
   :did-you-mean did-you-mean})

;; The engine owns the fn-component wrapper; the TUI side teaches it the
;; IComponent protocol (render to lines, no input, no extra cache state).
(extend-type kmet.hikap.core.ComponentFn
  protocols/IComponent
  (render [this width] (engine/render-component this width))
  (handle-input [_this _data] nil)
  (invalidate [_this] nil)
  (dispose [this] (engine/dispose-component this)))

;; ═══════════════════════════════════════════════════════════════════════════
;; Public facade — the TUI-bound entry points
;; ═══════════════════════════════════════════════════════════════════════════

(defn compile-element
  "Compile one tree node into a live component (fresh construction —
   reconcile against an empty previous pool). Returns nil for nil."
  [el]
  (engine/compile-element tui-backend el))

(defn compile-tree
  "Compile a whole tree: one element VECTOR, or a sequence of elements
   spliced as multiple roots. Returns a single component, a vector of
   components, or nil."
  [tree]
  (engine/compile-tree tui-backend tree))

(defn dispose-tree!
  "Dispose every DSL-owned component inside COMPS — a compiled component,
   a sequence of them, or nil. Foreign spliced records are left alone."
  [comps]
  (engine/dispose-tree! tui-backend comps))

(defn reconcile!
  "Diff TREE against KIDS-ATOM's current items and install the result —
   the ComponentFn render pass."
  [kids-atom tree]
  (engine/reconcile! tui-backend kids-atom tree))

(defn- render-compiled [compiled width]
  (engine/render tui-backend compiled width))

(defn render-lines
  "Headless render: compile TREE and return the exact lines the frame loop
   would draw. No tty, no sleeps — fast-path test material. DSL-built
   components are disposed afterwards (their reactions unwound); foreign
   spliced records are left alone."
  [tree width]
  (let [compiled (compile-tree tree)]
    (try
      (render-compiled compiled width)
      (finally
        (dispose-tree! compiled)))))

(defn materialize-ref!
  "The component REF points at, compiling OWNER's tree first when the ref is
   still empty. WIDTH (default 80) only shapes the discarded render;
   structure is what the ref needs. Returns nil when the element is
   genuinely absent from the tree."
  ([owner ref] (materialize-ref! owner ref 80))
  ([owner ref width]
   (engine/materialize-ref! tui-backend owner ref width)))

(defn root
  "Mount TREE-OR-FN as an IComponent — the one way trees enter the TUI.
   See kmet.hikap.core/root."
  [tree-or-fn]
  (engine/root tui-backend tree-or-fn))


