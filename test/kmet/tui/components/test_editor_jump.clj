(ns kmet.tui.components.test-editor-jump
  (:require [clojure.test :as t]
            [kmet.tui.components.editor :as editor]
            [kmet.tui.core :as core]))

(defn- editor-at [text line col]
  (let [e (editor/make-editor)]
    (editor/editor-set-text! e text)
    (swap! (:state-atom e) assoc :cursor-line line :cursor-col col)
    e))

(defn- jump! [e dir char]
  (#'editor/enter-jump-mode e dir)
  (core/handle-input e char)
  @(:state-atom e))

(t/deftest test-jump-to-matching-char
  (t/is (= [1 0] (let [st (jump! (editor-at "abc\ndef" 0 0) :forward "d")]
                   [(:cursor-line st) (:cursor-col st)])))
  (t/is (= [0 1] (let [st (jump! (editor-at "abc\ndef" 1 3) :backward "b")]
                   [(:cursor-line st) (:cursor-col st)]))))

(t/deftest test-jump-absent-char-is-noop
  (doseq [dir [:forward :backward]
          [line col] [[0 0] [1 3]]]
    (let [e (editor-at "abc\ndef" line col)
          before @(:state-atom e)
          after (jump! e dir "z")]
      (t/is (= before after)
            (str "absent char " dir " from " line ":" col))
      (t/is (nil? @(:jump-mode e))))))
