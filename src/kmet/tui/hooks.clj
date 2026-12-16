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
   no-op: a failed registration must not fail startup. Returns a zero-arg
   removal fn (idempotent, never throws), or nil when registration failed."
  [f]
  (try
    (let [hook (Thread. (fn [] (try (f) (catch Throwable _ nil))))]
      (.addShutdownHook (Runtime/getRuntime) hook)
      (fn []
        (try (.removeShutdownHook (Runtime/getRuntime) hook)
             (catch Throwable _ nil))
        nil))
    (catch Throwable _ nil)))

(defn remove-process-exit-hook!
  "Invoke and clear the remover stored in HOOK-ATOM by on-process-exit!.
   Idempotent; nil-safe."
  [hook-atom]
  (when-some [remove! (some-> hook-atom deref)]
    (reset! hook-atom nil)
    (remove!))
  nil)
