(ns kmet.tui.hooks
  "TUI lifecycle hooks the renderer does not own: writing protocol sequences
   through the live terminal, and work that must run before tui-stop releases
   it (the OSC 7577 clear)."
  (:require [kmet.tui.terminal :as terminal]))

(defn write!
  "Write TEXT through the live terminal backend for protocol sequences the
   renderer does not own (OSC 7577 program resume). No-op before the terminal
   starts."
  [tui text]
  (when-let [term @(:terminal tui)]
    (terminal/write-output term text))
  nil)

(defn tui-on-stop!
  "Register F to run once before tui-stop releases the terminal, so a hook can
   still write escape sequences. Returns nil."
  [tui f]
  (when-let [stop-hooks (:stop-hooks tui)]
    (swap! stop-hooks conj f))
  nil)

(defn run-stop-hooks!
  "Run and clear TUI's stop hooks. Called by tui-stop before it marks the TUI
   stopped."
  [tui]
  (when-let [stop-hooks (:stop-hooks tui)]
    (doseq [f @stop-hooks]
      (try (f) (catch Throwable _)))
    (reset! stop-hooks []))
  nil)

(defn on-process-exit!
  "Register F to run on process exit. The hook never throws, and a host
   without shutdown hooks (or a JVM already shutting down) is a silent
   no-op: a failed registration must not fail startup. Returns nil."
  [f]
  (try
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. (fn [] (try (f) (catch Throwable _ nil)))))
    (catch Throwable _ nil))
  nil)
