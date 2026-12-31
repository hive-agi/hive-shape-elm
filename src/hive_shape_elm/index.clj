;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.index
  "A whole Elm root's declarations and relations, as hive-shape's IndexAnswer.

   Answers `IndexAnswer | {:error :reason}` and NEVER dies. A helper that
   crashes is neither, and a consumer cannot tell that apart from an empty
   project.

   Nodes: one per module (`Store/*module*`), declaration (`Store/save`) and
   constructor (`Store/Outcome.Saved`).

   Edges: `:imports` between modules; `:calls` and `:usage` between
   declarations; `:tests` from an elm-test `Test` value to each declaration
   outside the test directory it names. Every edge joins two nodes of the
   answer and states its `:confidence` (`calc.graph` holds the grades).

   There is no `:inherits` and no `:defines-method` edge: Elm has neither
   subtypes nor methods. A constructor names its type in `:parent`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.edges :as edges]
            [hive-shape-elm.calc.graph :as graph]
            [hive-shape-elm.collect :as collect]
            [hive-shape-elm.parse :as parse]))

(defn source-dirs
  "The `source-directories` of the elm.json at `root`, or `[\"src\"]`.

   Read as text rather than parsed: the one key needed is a flat list of
   strings, and a JSON dependency for that would be a maintenance surface for
   three lines of answer."
  [root]
  (let [f (io/file root "elm.json")]
    (or (when (.isFile f)
          (let [s (slurp f)]
            (when-let [[_ body] (re-find #"\"source-directories\"\s*:\s*\[([^\]]*)\]" s)]
              (->> (re-seq #"\"([^\"]+)\"" body) (map second) vec seq))))
        ["src"])))

(defn- package-row [{:keys [module rel test-file?]}]
  {:module module :name module
   :dir (if (str/includes? rel "/") (str/replace rel #"/[^/]*$" "") "")
   :files (if test-file? 0 1) :test-files (if test-file? 1 0)})

(defn answer
  "A linked root (`collect/linked`) as an IndexAnswer."
  [root {:keys [files unparsed errors missing-packages]}]
  (let [ids (graph/id-table files)
        ns (edges/nodes files ids)
        es (edges/edges files ids)]
    {:root (str root)
     :language :elm
     :source-directories (vec (source-dirs root))
     :packages (mapv package-row files)
     :nodes ns
     :edges es
     :errors errors
     :stats (merge {:nodes (count ns)
                    :packages (count files)
                    :edges (count es)
                    :errors (count unparsed)
                    :missing-packages (count missing-packages)}
                   (edges/call-coverage files))}))

(defn index-module
  "Index `root`. With `{:probe? true}` answers `{:available? bool}` without
   indexing anything."
  [root opts]
  (let [host (or (:host opts) elmast/host)]
    (if (:probe? opts)
      {:available? (parse/available? host)}
      (answer root (collect/linked host root)))))
