(ns kmet.tui.scripts.lint
  "Lint src, test, and scripts in both host reader views. clj-kondo resolves only
   standard reader features, so each view projects its :bb/:jolt tokens
   to :clj under target/lint-<view>/; the jolt pass layers the
   .clj-kondo-jolt config on the base .clj-kondo config."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]))

(def ^:private roots ["src" "test" "scripts"])

(def ^:private views
  [{:name "bb" :token ":bb" :overlay nil}
   {:name "jolt" :token ":jolt" :overlay ".clj-kondo-jolt"}])

(defn- lint-files []
  (->> roots
       (mapcat #(fs/glob % "**.{clj,cljc}"))
       (map str)
       vec))

(defn- rewrite-feature
  "Rewrite TOKEN to :clj as a reader-conditional feature key."
  [content token]
  (str/replace content
               (re-pattern (str "(#\\?@?\\(\\s*)" token "(?=\\s)"))
               "$1:clj"))

(defn- project!
  [view]
  (let [dir (str "target/lint-" (:name view))]
    (fs/delete-tree dir)
    (doseq [src (lint-files)]
      (let [content (slurp src)
            content (if (str/ends-with? src ".cljc")
                      (rewrite-feature content (:token view))
                      content)
            dest (str (fs/file dir src))]
        (fs/create-dirs (fs/parent dest))
        (spit dest content)))
    dir))

(defn- run-view!
  [view]
  (let [dir (project! view)
        res (p/sh {:continue true :out :string :err :string
                   :extra-env (when-let [overlay (:overlay view)]
                                {"CLJ_KONDO_EXTRA_CONFIG_DIR"
                                 (str (fs/absolutize overlay))})}
                  "clj-kondo" "--lint" (str dir "/src") (str dir "/test"))
        strip (fn [s] (str/replace (str s) (str dir "/") ""))]
    (when (seq (str (:err res)))
      (binding [*out* *err*] (print (strip (:err res)))))
    (print (strip (:out res)))
    (flush)
    (:exit res)))

(defn lint!
  "Lint both reader views; returns the exit code (0 = clean)."
  []
  (let [exits (mapv run-view! views)]
    (cond
      (every? zero? exits) 0
      (some #(= 3 %) exits) 3
      :else 2)))
