(ns kmet.tui.terminal-jline
  "JLine 4.x terminal backend (bb bundles 4.4.7; the JVM uses the pin in
   deps.edn) — the only
   namespace that imports org.jline.*. Port of @earendil-works/pi-tui
   ProcessTerminal's platform half as kmet runs it on bb/JVM: raw mode and
   timed reads from JLine, live width/height from the terminal, plus the
   stty snapshot workaround around JLine's own FFM termios handling."
  (:require [clojure.string :as str]
            [kmet.tui.terminal-escape :as lib]
            [kmet.tui.terminal :as term])
  (:import (org.jline.terminal TerminalBuilder Terminal)
           (org.jline.utils NonBlockingReader)))

(defn- read-bounded
  "Read P's (a raw java.lang.Process) stdout with a 2000ms deadline. On
   timeout the child is destroyed (which unblocks the reader) and nil is
   returned — a bounded read must not leave the child or its reader thread
   behind. Returns the string otherwise."
  [p]
  (or (deref (future (slurp (.getInputStream p))) 2000 nil)
      (do (try (.destroy p) (catch Exception _))
          (try (.destroyForcibly p) (catch Exception _))
          nil)))

(defn- run-stty
  "Run `stty` with inherited stdin so it sees the controlling terminal
   (Java's default pipe-redirect hides it). Returns trimmed stdout, or nil
   when stty is unavailable or fails (Windows, non-tty stdin, ...). The
   stream read is bounded — a hung stty must never block startup or exit."
  [& args]
  (try
    (let [pb (ProcessBuilder. (into-array String (cons "stty" args)))
          _ (.redirectInput pb java.lang.ProcessBuilder$Redirect/INHERIT)
          _ (.redirectErrorStream pb true)
          p (.start pb)
          out (read-bounded p)]
      (when out
        (.waitFor p)
        (let [out (str/trim out)]
          (when (seq out) out))))
    (catch Exception _ nil)))

(defn- capture-stty-snapshot
  "The full `stty -g` saved-state string of the current terminal, or nil."
  []
  (run-stty "-g"))

(def ^:private utf8-codepage 65001)

(defn- chcp-output->codepage
  "The code page parsed from chcp's output — `Active code page: 437` —
   or nil when the output carries no number (a failure message)."
  [out]
  (when-let [[_ n] (re-find #"(\d+)" (or out ""))]
    (Long/parseLong n)))

(defn- run-chcp
  "Run the Windows console code-page tool chcp.com with ARGS, answering
   the active code page when it prints one, nil on non-Windows, no
   console, or any failure. Spawned by absolute path: ProcessBuilder did
   not find the extensionless bare name, and the child must share kmet's
   console for the setting to be visible (it does on a TTY).
   Bounded like run-stty — a hung chcp must never delay startup or exit."
  [& args]
  (when-let [exe (some-> (System/getenv "SystemRoot") (str "\\System32\\chcp.com"))]
    (try
      (let [pb (ProcessBuilder. (into-array String (cons exe args)))
            _ (.redirectErrorStream pb true)
            p (.start pb)
            out (read-bounded p)]
        (when out
          (.waitFor p)
          (chcp-output->codepage out)))
      (catch Exception _ nil))))

(defn- enter-utf8-codepage!
  "Switch the console to UTF-8 (code page 65001) — JLine writes UTF-8
   bytes through its writer, and a console on its OEM code page (437 on
   en-US) renders them as mojibake. Answers the previous code page when
   it changed, nil when there was nothing to do (already UTF-8, no
   console, or a non-Windows host)."
  []
  (when-let [current (run-chcp)]
    (when-not (= current utf8-codepage)
      (run-chcp (str utf8-codepage))
      current)))

(defn- restore-codepage!
  "Restore the console code page start! switched, once."
  [term]
  (when-let [cp (second (swap-vals! (:codepage-atom term) (constantly nil)))]
    (run-chcp (str cp)))
  nil)

(defn- shutdown!
  "stop! body: bracketed paste off, raw mode off, code page and stty
   state restored. The shared lock serializes the render loop's normal
   restore and the TUI's process-exit hook: the first caller restores,
   later ones are no-ops."
  [term]
  (let [lock (:restore-lock term)]
    (locking lock
      (let [was-running? @(:running-ref term)]
        (reset! (:running-ref term) false)
        (if was-running?
          (try
            (try
              (when-let [w (:writer term)]
                (.write w lib/BRACKETED-PASTE-OFF)
                (.flush w))
              (finally
                (restore-codepage! term)
                (.close (:terminal term))))
            (finally
              ;; Re-apply the pre-raw-mode terminal state even when the writer
              ;; or close above throws. JLine's own restore misses the baud
              ;; rate (see create-terminal) and may leave speed 0.
              (when-let [snapshot @(:stty-snapshot-atom term)]
                (run-stty snapshot))))
          (restore-codepage! term))))
    term))

(defrecord JLineTerminal [^Terminal terminal ^NonBlockingReader reader ^java.io.Writer writer
                          input-handler resize-handler running-ref restore-lock
                          progress-interval-atom stty-snapshot-atom codepage-atom]

  term/ITerminal
  (start! [this on-input on-resize]
    ;; The restore lock is shared by every record copy: a shutdown hook
    ;; holding the creation record must wait for a start!/stop! on the
    ;; started copy, and vice versa.
    (let [lock (:restore-lock this)]
      (locking lock
        (try
          (reset! (:codepage-atom this) (enter-utf8-codepage!))
          (.enterRawMode (:terminal this))
          ;; Mark running before the paste-on write: a failure there must
          ;; still run the restore.
          (reset! (:running-ref this) true)
          (let [w (:writer this)]
            (.write w lib/BRACKETED-PASTE-ON)
            (.flush w))
          (assoc this :input-handler on-input
                 :resize-handler on-resize)
          (catch Throwable e
            (try (shutdown! this) (catch Throwable _ nil))
            (throw e))))))

  (stop! [this] (shutdown! this))

  (started? [this] (boolean @(:running-ref this)))

  (write-output [this s]
    (when-let [w (:writer this)]
      (.write w s)
      (.flush w)
      (lib/write-log! s)))

  (read-input [this timeout-ms]
    (if-let [r (:reader this)]
      (.read r (long timeout-ms))
      -1))

  (columns [this] (.getWidth (:terminal this)))
  (rows [this] (.getHeight (:terminal this)))
  (set-progress! [this active]
    (term/apply-progress! this (:progress-interval-atom this) active)))

(defn create-terminal []
  (let [;; JLine's FFM termios mapping (FfmUnixSysTerminal on aarch64 Linux)
        ;; writes a baud rate of 0 the moment the terminal is constructed —
        ;; capture the cooked-state `stty -g` snapshot BEFORE that, so stop!
        ;; can restore the real speed (and flags) after JLine's own restore.
        snapshot (capture-stty-snapshot)
        t (TerminalBuilder/terminal)]
    (map->JLineTerminal {:terminal t
                         :reader (.reader t)
                         :writer (.writer t)
                         :running-ref (atom false)
                         :restore-lock (Object.)
                         :progress-interval-atom (atom nil)
                         :stty-snapshot-atom (atom snapshot)
                         :codepage-atom (atom nil)})))
