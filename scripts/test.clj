(ns kmet.tui.scripts.test
  "Discover and run the TUI test namespaces."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :as t]))

(defn- test-source?
  "True for a test source file: not a fixture or a helper namespace
   that declares no deftests."
  [path]
  (let [s (str path)]
    (and (re-matches #".*\.cljc?$" s)
         (not (str/includes? s "fixtures"))
         (boolean (re-find #"(?m)^\s*\((?:\w+/)?deftest\b" (slurp s))))))

(defn discover-namespaces
  "Test namespaces under test/, derived from files that declare deftests."
  []
  (->> (fs/glob "test" "**.{clj,cljc}")
       (map str)
       (filter test-source?)
       (map (fn [path]
              (-> path
                  (str/replace "\\" "/")
                  (str/replace #"^test/" "")
                  (str/replace #"\.cljc?$" "")
                  (str/replace "/" ".")
                  (str/replace "_" "-")
                  symbol)))
       sort
       vec))

(defn run-suite!
  "Run the given namespace symbols, or every discovered test namespace.
   Returns 0 on success and 1 on failures/errors."
  [args]
  (let [nss (if (seq args)
              (mapv symbol args)
              (discover-namespaces))
        _ (when (empty? nss)
            (throw (ex-info "no tui test namespaces found" {})))]
    (doseq [ns-sym nss] (require ns-sym))
    (let [{:keys [fail error]} (apply t/run-tests nss)]
      (if (pos? (+ fail error)) 1 0))))
