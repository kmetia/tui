(ns exit-without-stop
  "Spawned by kmet.tui.test-exit-restore: start a TUI against a
   recording stub terminal and leave the process without tui-stop,
   so only the process-exit hook can restore it."
  (:require [clojure.string :as str]
            [kmet.tui.core :as core]
            [kmet.tui.terminal :as term]))

(defn- out! [s]
  (print (str s))
  (flush))

(def writes (atom []))
(def stops (atom 0))
(def stopped? (atom false))

(def terminal
  (reify term/ITerminal
    (start! [this _ _] this)
    (stop! [_]
      ;; Model the backend's idempotent stop!: the render loop and
      ;; the exit hook may both call it, only one restores.
      (when (compare-and-set! stopped? false true)
        (swap! stops inc)
        (out! (str "STOPPED cursor="
                   (boolean (some #(str/includes? % "\u001b[?25h") @writes))
                   " kitty="
                   (boolean (some #(str/includes? % "\u001b[<u") @writes))
                   " stops=" @stops "\n"))))
    (started? [_] true)
    (write-output [_ s] (swap! writes conj s))
    (read-input [_ _] (do (Thread/sleep 10) -1))
    (columns [_] 80)
    (rows [_] 24)
    (set-progress! [_ _] nil)))

(let [tui (core/create-tui terminal)]
  (future (core/tui-start tui))
  ;; Wait until the render loop entered the terminal; then exit the
  ;; process with tui-stop still pending.
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (while (and (not @(:keyboard-protocol-pushed? tui))
                (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20)))
  (out! "READY\n")
  (System/exit 0))
