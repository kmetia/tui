(ns kmet.tui.components.expandable-text
  "ExpandableText — a Text whose content switches between collapsed and
   expanded variants (pi: interactive-mode ExpandableText). Content is
   produced by (fn [] string) so a rebuild (theme change) can re-run the
   fns and regenerate pre-baked colors; set-expanded! switches the variant."
  (:require [kmet.tui.protocols :as protocols]
            [kmet.tui.components.text :as text]
            [kmet.reakt.core :as r]
            [kmet.hikap.component :refer [track!]]
            [kmet.tui.macros :refer [defcomponent]]))

(defcomponent ExpandableText [collapsed-fn expanded-fn expanded?-atom text-comp cache-atom]
  (render [this width]
    (if-some [tc @text-comp]
      (track! this width
        ;; The inner Text's text atom changes on set-expanded!/rebuild! —
        ;; read it explicitly (helper/protocol calls are not lexically
        ;; rewritten) so this cache invalidates on content switches.
        (r/tracked-deref (:text-atom tc))
        (protocols/render tc width))
      []))
  (invalidate [_this]
    (when-some [tc @text-comp]
      (protocols/invalidate tc)))

  (dispose [_this]
    ;; the inner Text renders inside this component (registering its own
    ;; track! watches) but is not a container child — dispose it explicitly
    ;; and drop the reference so a retained record cannot pin it.
    (when-some [tc @text-comp]
      (reset! text-comp nil)
      (protocols/dispose tc))))

(defn make-expandable-text
  "Create an ExpandableText.
   collapsed-fn / expanded-fn — (fn [] string) producing the two variants.
   Options:
     :expanded? — initial expansion state (default false)
     :padding-x / :padding-y — passed to the inner Text (default 0)"
  [collapsed-fn expanded-fn & {:keys [expanded? padding-x padding-y]
                               :or {expanded? false padding-x 0 padding-y 0}}]
  (map->ExpandableText
   {:collapsed-fn collapsed-fn
    :expanded-fn expanded-fn
    :expanded?-atom (atom (boolean expanded?))
    :text-comp (atom (text/make-text ((if expanded? expanded-fn collapsed-fn))
                                     padding-x padding-y))
    :cache-atom (atom nil)}))

(defn- refresh-text!
  "Re-render the inner Text from the current expansion state, if still live."
  [comp]
  (when-some [tc @(:text-comp comp)]
    (text/text-set! tc
                    ((if @(:expanded?-atom comp)
                       (:expanded-fn comp)
                       (:collapsed-fn comp)))))
  nil)

(defn expandable-text-set-expanded!
  "Set the expansion state, switching the displayed content (pi: setExpanded)."
  [comp expanded?]
  (when (not= (boolean expanded?) @(:expanded?-atom comp))
    (reset! (:expanded?-atom comp) (boolean expanded?))
    (refresh-text! comp))
  nil)

(defn expandable-text-get-expanded
  "Current expansion state."
  [comp]
  @(:expanded?-atom comp))

(defn expandable-text-rebuild!
  "Re-run the content fns for the current expansion state. Call when the
   strings produced by the fns may have changed (theme changes: colors are
   pre-baked into the content)."
  [comp]
  (refresh-text! comp))