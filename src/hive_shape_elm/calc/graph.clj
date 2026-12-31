;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.graph
  "A root's files, linked: every site of every declaration resolved. Pure.

   The ONE resolution behind both `index` and `refs`, so an edge and a rename
   cannot disagree about what a name means.

   A target is `{:file rel :key key}` for a declaration under the root and
   `{:external package :module m :key key}` for one in a package.

   Grades:
     1.0  the module's own declaration, or an import read through the elm.json
          that owns the file
     0.9  the same, beside an `exposing (..)` of a module that was not read:
          the compiler would reject the name if that module exposed it too;
          or no elm.json owns the file and the module lies beside it
     0.5  no elm.json owns the file and one file under the root has the name;
          in `refs`, a name two imports supply, which does not compile"
  (:require [hive-shape-elm.calc.ids :as ids]
            [hive-shape-elm.calc.project :as project]
            [hive-shape-elm.calc.scope :as scope]))

(def ^:const module-key
  "The key of the node that stands for a module. No Elm name has a `*`."
  "*module*")

(def grades {:proven 1.0 :beside-unread 0.9 :ambiguous 0.5})

(defn- interfaces
  "{rel {:own own-names :exposed interface}} of the parsed files."
  [files]
  (into {}
        (map (fn [{:keys [rel declared exposing]}]
               (let [own (scope/own-names declared (fn [k] {:file rel :key k}))]
                 [rel {:own own :exposed (scope/restrict own exposing)}])))
        files))

(defn- file-imports
  "A file's import entries, the compiler's own first. elm/core writes all of
   its imports itself."
  [owners {:keys [imports]}]
  (if (some #(= "elm/core" (:name %)) owners)
    imports
    (concat scope/default-imports imports)))

(defn- resolve-import
  "The import entry `i` of `file`, with where its module was found."
  [{:keys [table projects ifaces]} packages file i]
  (let [m (:module i)
        r (project/resolve-module table projects file m)]
    (cond
      (:file r) (assoc i :found (:file r) :grade (:confidence r)
                       :interface (get-in ifaces [(:file r) :exposed]))
      (:several r) (assoc i :several (:several r))
      (get packages m) (assoc i :interface (get packages m)))))

(defn- grade-of
  "How sure a resolved `target` named in `rel` is."
  [rel import-grades {:keys [target unread]}]
  (cond-> (if (= rel (:file target)) (:proven grades)
              (get import-grades (:file target) (:proven grades)))
    unread (min (:beside-unread grades))))

(defn- link-site [file-scope rel import-grades site]
  (let [r (scope/lookup file-scope site)]
    (cond-> (merge site r)
      (:target r) (assoc :confidence (grade-of rel import-grades r)))))

(defn- link-file
  [{:keys [projects ifaces] :as ctx} packages-of {:keys [rel] :as file}]
  (let [owners (project/owners projects file)
        packages (packages-of file)
        imports (keep #(resolve-import ctx packages file %) (file-imports owners file))
        written (map #(or (resolve-import ctx packages file %) %) (:imports file))
        by-module (into {} (map (juxt :module :interface)) imports)
        import-grades (into {} (keep (fn [{:keys [found grade]}] (when found [found grade]))) imports)
        sc (scope/file-scope (get-in ifaces [rel :own]) (file-imports owners file) by-module)
        link #(link-site sc rel import-grades %)]
    (-> file
        (assoc :test-file? (project/test-file? projects file)
               :imports (vec written))
        (update :decls (fn [ds]
                         (mapv (fn [d]
                                 (cond-> (update d :sites #(mapv link %))
                                   (:result d) (update :result link)
                                   (:head d) (update :head link)))
                               ds))))))

(defn link
  "`files` are summaries (`calc.summary`) each with its `:rel`; `projects`
   the root's elm.json files; `packages-of` answers a file's package modules
   as `{module interface}`. -> the files, every site resolved."
  [files projects packages-of]
  (let [ctx {:projects projects
             :table (project/module-table files)
             :ifaces (interfaces files)}]
    (mapv #(link-file ctx packages-of %) files)))

(defn id-table
  "`{:id-of {[rel key] id} :of-id {id [rel key]}}` over linked `files`: the
   module's own node first, then each declaration and its constructors in
   source order. A later holder of a taken id is suffixed by `ids/uniquify`."
  [files]
  (let [rows (ids/uniquify
              (for [{:keys [rel module declared]} files
                    k (cons module-key (map :key declared))]
                {:id (ids/mint module k) :at [rel k]}))]
    {:id-of (into {} (map (juxt :at :id)) rows)
     :of-id (into {} (map (juxt :id :at)) rows)}))

;; =============================================================================
;; Tests
;; =============================================================================

(def ^:private test-makers
  #{"test" "describe" "concat" "fuzz" "fuzz2" "fuzz3" "fuzzWith" "todo" "skip" "only"})

(defn test-value?
  "True when declaration `d` is an elm-test `Test`: its annotation says so,
   or, without one, its body applies a function of module `Test` that builds
   one. `module-of` answers the module of a file under the root."
  [module-of {:keys [result head arity]}]
  (let [of-test? (fn [{:keys [target]}]
                   (= "Test" (if (:file target) (module-of (:file target)) (:module target))))]
    (boolean
     (or (and result (zero? (or arity 0)) (of-test? result) (= "Test" (-> result :target :key)))
         (and head (of-test? head) (test-makers (-> head :target :key)))))))
