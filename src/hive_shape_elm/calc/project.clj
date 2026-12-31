;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.project
  "Which file an `import` means. Pure.

   A root may hold several elm.json, so one module name may be several files
   (every example directory has a `Main`). An import is read inside the
   PROJECTS that own the importing file: those whose source directories hold
   it. Paths are relative to the root, `/`-separated, \"\" for the root itself.

   A project is `{:dir :source-dirs :test-dir :type :name :elm-version
   :dependencies {package version-or-range}}`."
  (:require [clojure.string :as str]))

(defn normalise
  "Join and clean path segments; nil when the path climbs out of the root."
  [& parts]
  (let [segs (reduce (fn [acc s]
                       (case s
                         ("" ".") acc
                         ".." (if (seq acc) (pop acc) (reduced nil))
                         (conj acc s)))
                     []
                     (mapcat #(str/split (str %) #"/") parts))]
    (when segs (str/join "/" segs))))

(defn project-of
  "A parsed elm.json at the root-relative directory `dir` -> a project.
   `:dependencies` are the DIRECT ones, the only ones a module may import.
   elm-test compiles `tests/` beside the source directories."
  [dir {:keys [type name source-directories dependencies test-dependencies]}]
  (let [app? (= "application" type)
        direct (fn [d] (if app? (:direct d) d))
        text (fn [m] (into {} (map (fn [[k v]] [(subs (str k) 1) v])) m))]
    {:dir dir
     :type (if app? :application :package)
     :name name
     :source-dirs (vec (keep #(normalise dir %) (if app? source-directories ["src"])))
     :test-dir (normalise dir "tests")
     :dependencies (text (merge (direct test-dependencies) (direct dependencies)))}))

(defn under?
  "True when `path` lies below directory `dir`."
  [dir path]
  (or (= "" dir) (str/starts-with? path (str dir "/"))))

(defn base-dir
  "The source directory a file's module name implies: `a/src/B/C.elm`
   declaring `B.C` lies in `a/src`. nil when the two disagree."
  [rel module]
  (let [tail (str (str/replace module "." "/") ".elm")]
    (cond
      (= rel tail) ""
      (str/ends-with? rel (str "/" tail)) (subs rel 0 (- (count rel) (count tail) 1)))))

(defn owners
  "The projects whose source or test directory is the one `file` lies in."
  [projects {:keys [rel module]}]
  (when-let [base (base-dir rel module)]
    (filterv (fn [{:keys [source-dirs test-dir]}] (some #{base} (conj source-dirs test-dir)))
             projects)))

(defn test-file?
  "True when `file` lies in the test directory of a project."
  [projects {:keys [rel]}]
  (boolean (some #(under? (:test-dir %) rel) projects)))

(defn module-table
  "Files (`{:rel :module}`) -> {[base-dir module] rel}."
  [files]
  (into {} (keep (fn [{:keys [rel module]}]
                   (when-let [b (base-dir rel module)] [[b module] rel])))
        files))

(defn resolve-module
  "The file `module` names when imported by `file`:

     {:file rel :confidence 1.0}  through the elm.json that owns `file`
     {:file rel :confidence 0.9}  no elm.json owns `file`; the module lies
                                  under the same source directory
     {:file rel :confidence 0.5}  neither, but one file has that name
     {:several [rel ...]}         several files fit
     nil                          not under the root"
  [table projects {:keys [rel] :as file} module]
  (let [own (owners projects file)
        one (fn [rels confidence]
              (case (count rels)
                0 nil
                1 {:file (first rels) :confidence confidence}
                {:several (vec (sort rels))}))]
    (if (seq own)
      (one (into #{} (keep (fn [b] (get table [b module])))
                 (mapcat #(conj (:source-dirs %) (:test-dir %)) own))
           1.0)
      (or (when-let [r (get table [(base-dir rel (:module file)) module])]
            {:file r :confidence 0.9})
          (one (into #{} (keep (fn [[[_ m] r]] (when (= m module) r))) table) 0.5)))))

;; =============================================================================
;; Package versions
;; =============================================================================

(defn version
  "\"1.0.5\" -> [1 0 5]; nil when it is not a version."
  [s]
  (when-let [[_ & ns] (re-matches #"(\d+)\.(\d+)\.(\d+)" (str s))]
    (mapv parse-long ns)))

(defn admits?
  "True when `constraint`, an exact version or `1.0.0 <= v < 2.0.0`, admits
   version string `v`."
  [constraint v]
  (if-let [[_ lo a b hi] (re-matches #"(\S+) (<=?) v (<=?) (\S+)" (str constraint))]
    (let [c (fn [op x y] (let [n (compare (version x) (version y))]
                           (if (= "<" op) (neg? n) (not (pos? n)))))]
      (boolean (and (version v) (c a lo v) (c b v hi))))
    (= constraint v)))

(defn pick-version
  "The highest of the installed `versions` that `constraint` admits, or nil."
  [constraint versions]
  (last (sort-by version (filter #(admits? constraint %) versions))))
