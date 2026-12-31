;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.boundary.packages
  "What the packages of an Elm project expose, read from the compiler's own
   cache: `<ELM_HOME>/0.19.x/packages/<author>/<name>/<version>/docs.json`.

   Read only. A package that is not in the cache is not downloaded: it is
   reported, and names that can only come from it stay unresolved."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.calc.project :as project]
            [hive-shape-elm.calc.scope :as scope]))

(def ^:dynamic *elm-home*
  "An explicit ELM_HOME, outranking the environment. The seam a test binds."
  nil)

(defn elm-home
  "The directory elm keeps its packages in, as elm itself picks it."
  []
  (or (not-empty (str *elm-home*))
      (not-empty (System/getenv "ELM_HOME"))
      (str (System/getProperty "user.home") "/.elm")))

(defn- subdirs [f]
  (->> (.listFiles (io/file f)) (filter #(.isDirectory ^java.io.File %))))

(defn- package-dir
  "The cached directory of the version of `package` that `constraint` admits,
   over every compiler version's cache; nil when none is there."
  [home package constraint]
  (let [found (for [c (subdirs home)
                    :when (str/starts-with? (.getName ^java.io.File c) "0.19")
                    v (subdirs (io/file c "packages" package))
                    :when (.isFile (io/file v "docs.json"))]
                [(.getName ^java.io.File v) v])
        v (project/pick-version constraint (map first found))]
    (some (fn [[n f]] (when (= n v) f)) found)))

(defn- read-docs
  "docs.json of `package` -> `{module interface}`, or nil when unreadable."
  [dir package]
  (try
    (into {}
          (map (fn [{m :name :as doc}]
                 [m (scope/docs-interface
                     doc (fn [k] {:external package :module m :key k}))]))
          (json/read-str (slurp (io/file dir "docs.json")) :key-fn keyword))
    (catch Exception _ nil)))

(defn load-packages
  "`dependencies`, `{package constraint}`, -> `{:modules {module interface}
   :missing [package ...]}`."
  [dependencies]
  (let [home (elm-home)]
    (reduce (fn [acc [package constraint]]
              (if-let [ms (some-> (package-dir home package constraint) (read-docs package))]
                (update acc :modules merge ms)
                (update acc :missing conj package)))
            {:modules {} :missing []}
            (sort dependencies))))
