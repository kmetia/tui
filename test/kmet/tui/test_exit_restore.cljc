(ns kmet.tui.test-exit-restore
  "Process-exit restore integration: spawn a fresh bb so the shutdown
   hook actually runs. bb/JVM only (Jolt has its own backend hooks); on
   Jolt the namespace body is empty."
  #?(:bb
     (:require [clojure.test :as t :refer [deftest]]
               [clojure.string :as str]
               [babashka.process :as proc])))

#?(:bb
   (do
     (deftest ^:slow test-process-exit-restores-without-tui-stop
       (t/testing "a System/exit that skips tui-stop still shows the
                   cursor and pops the Kitty protocol before the backend
                   restores the terminal"
         (let [{:keys [out err]} (proc/sh ["bb" "-f"
                                           "test/fixtures/exit_without_stop.clj"]
                                          {:out :string :err :string})]
           (t/is (str/includes? out "READY")
                 (str "fixture did not reach the exit: " err))
           (t/is (str/includes? out "STOPPED")
                 "the process-exit hook called stop!")
           (t/is (str/includes? out "cursor=true")
                 "the hook showed the cursor")
           (t/is (str/includes? out "kitty=true")
                 "the hook popped the Kitty keyboard protocol")
           (t/is (str/includes? out "stops=1")
                 "the terminal was restored exactly once"))))))
