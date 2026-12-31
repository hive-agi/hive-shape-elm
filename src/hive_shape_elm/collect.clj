;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.collect
  "A root on disk -> its linked files. The I/O that `index` and `refs` share;
   everything decided about names is `calc.graph`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.boundary.packages :as packages]
            [hive-shape-elm.calc.graph :as graph]
            [hive-shape-elm.calc.project :as project]
            [hive-shape-elm.calc.summary :as summary]
            [hive-shape-elm.port :as port]))

(def skipped-dirs
  "Directories that never hold a project's own source."
  #{"elm-stuff" "node_modules" ".git"})

(defn- walk
  "Every regular file under `dir`, sorted, `skipped-dirs` not entered."
  [^java.io.File dir]
  (mapcat (fn [^java.io.File f]
            (cond
              (.isDirectory f) (when-not (skipped-dirs (.getName f)) (walk f))
              (.isFile f) [f]))
          (sort-by str (.listFiles dir))))

(defn root-files
  "`{:elm [[file rel] ...] :projects [[file dir] ...]}` under `root`."
  [root]
  (let [base (io/file root)
        rel (fn [f] (str/replace (str (.relativize (.toPath base) (.toPath ^java.io.File f))) "\\" "/"))
        fs (walk base)]
    {:elm (into [] (comp (filter #(str/ends-with? (str %) ".elm")) (map (juxt identity rel))) fs)
     :projects (into [] (comp (filter #(= "elm.json" (.getName ^java.io.File %)))
                              (map (fn [f] [f (str/replace (rel f) #"/?elm\.json$" "")])))
                     fs)}))

(defn- read-project [[f dir]]
  (try (project/project-of dir (json/read-str (slurp f) :key-fn keyword))
       (catch Exception e {:error (str (when (seq dir) (str dir "/")) "elm.json: " (ex-message e))})))

(defn- read-files
  "Each file's summary with its `:rel`, or `{:rel :error :reason}`."
  [host elm]
  (let [rel-of (into {} (map (fn [[f rel]] [(str f) rel])) elm)
        one (fn [path tree]
              (if (:error tree)
                {:rel (rel-of path) :error (:error tree) :reason (:reason tree)}
                (assoc (summary/summarise (slurp path) tree) :rel (rel-of path))))
        paths (mapv (comp str first) elm)]
    (if (satisfies? port/IAstBatch host)
      (port/asts-of host paths one)
      (mapv #(one % (port/ast-of host (slurp %))) paths))))

(defn- packages-reader
  "Answers a file's package modules, each project's set read once."
  [projects]
  (let [by-dir (into {} (map (fn [p] [(:dir p) (delay (packages/load-packages (:dependencies p)))]))
                     projects)
        core (delay (packages/load-packages {"elm/core" "1.0.0 <= v < 2.0.0"}))]
    {:missing (fn [] (into (sorted-set) (mapcat (comp :missing deref)) (vals by-dir)))
     :of (fn [file]
           (let [own (project/owners projects file)]
             (into {} (map :modules)
                   (if (seq own) (map #(deref (by-dir (:dir %))) own) [@core]))))}))

(defn linked
  "Read and link `root`:

     {:files [linked file ...]       see `calc.graph/link`
      :unparsed [{:rel :reason}]     files elm-syntax could not read
      :projects [...]
      :missing-packages [name ...]   dependencies absent from ELM_HOME
      :errors [string ...]}"
  [host root]
  (let [{:keys [elm projects]} (root-files root)
        ps (map read-project projects)
        good (vec (remove :error ps))
        {bad true ok false} (group-by (comp boolean :error) (read-files host elm))
        {:keys [missing of]} (packages-reader good)
        files (graph/link (vec ok) good of)
        absent (vec (missing))]
    {:files files
     :unparsed (vec bad)
     :projects good
     :missing-packages absent
     :errors (vec (concat (keep :error ps)
                          (map (fn [{:keys [rel reason]}] (str rel ": " reason)) bad)
                          (map #(str "package " % " is not in ELM_HOME; names only it can supply are not joined")
                               absent)))}))
