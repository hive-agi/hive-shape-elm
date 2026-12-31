;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.edges
  "Linked files (`calc.graph`) -> the index's nodes and edges. Pure.

   One edge per (from, to, relation), carrying the line of its first site and
   the best grade among its sites. A declaration that calls another has a
   `:calls` edge and no second `:usage` edge to it. Names in a package and
   names that could not be resolved have no edge: they are counted."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.graph :as graph]))

(def tag->label
  "elm-syntax tag -> IndexNode label, every one a label carto keeps. A
   constructor is labelled apart: `Function` when it takes arguments,
   `Constant` when it takes none."
  {"function" "Function" "port" "Function" "infix" "Function"
   "typeAlias" "Type" "typedecl" "Type" "destructuring" "Variable"})

(defn- name-of
  "The node name an id carries: a duplicate's `~2` included, because a
   consumer addresses a node by module and name."
  [module id]
  (subs id (inc (count module))))

(defn- exposes?
  "True when an exposing list lets the declared `row` out."
  [exposing {:keys [space name container]}]
  (or (= :all exposing)
      (boolean (some (fn [e]
                       (if container
                         (and (= container (:name e)) (:open? e))
                         (and (= name (:name e)) (= space (:space e)))))
                     exposing))))

(defn- module-node [id {:keys [rel module header-range test-file?]}]
  (let [[sl _ el _] (or header-range [1 1 1 1])]
    {:id id :label "Module" :name (name-of module id) :module module :file rel
     :line sl :end-line el :exported true :test (boolean test-file?)}))

(defn- positioned [node [nl nc _ nec]]
  (cond-> node nl (assoc :name-line nl :name-col nc :name-end-col nec)))

(defn- decl-nodes
  [id-of module-of exposed? {:keys [rel module test-file?]} d]
  (let [node (fn [key more]
               (let [id (id-of [rel key])]
                 (merge {:id id :name (name-of module id) :module module :file rel
                         :exported (exposed? key)
                         :test (or (boolean test-file?) (graph/test-value? module-of d))}
                        more)))]
    (cons (positioned (cond-> (node (:key d) {:label (tag->label (:tag d)) :line (:line d)
                                              :end-line (:end-line d)})
                        (:doc d) (assoc :doc (:doc d))
                        (:signature d) (assoc :signature (:signature d)))
                      (:name-range d))
          (map (fn [c]
                 (positioned (node (str (:key d) "." (:name c))
                                   {:label (if (pos? (:arity c)) "Function" "Constant")
                                    :parent (:name d) :line (:line c) :end-line (:end-line c)})
                             (:name-range c)))
               (:constructors d)))))

(defn nodes
  "Every module, declaration and constructor of `files`."
  [files {:keys [id-of]}]
  (let [module-of (into {} (map (juxt :rel :module)) files)]
    (into []
          (mapcat (fn [{:keys [rel exposing declared decls] :as f}]
                    (let [open (into {} (map (juxt :key #(exposes? exposing %))) declared)]
                      (cons (module-node (id-of [rel graph/module-key]) f)
                            (mapcat #(decl-nodes id-of module-of (fn [k] (boolean (open k))) f %)
                                    (filter #(seq (:key %)) decls))))))
          files)))

;; =============================================================================
;; Edges
;; =============================================================================

(defn- import-edges [id-of {:keys [rel imports]}]
  (for [{:keys [found grade name-range]} imports
        :when (and found (not= found rel))]
    {:from (id-of [rel graph/module-key]) :to (id-of [found graph/module-key])
     :rel :imports :line (first name-range) :confidence grade}))

(defn- site-edges
  "The `:calls`, `:usage` and `:tests` candidates of one declaration."
  [id-of test-file? module-of rel d]
  (let [from (id-of [rel (:key d)])
        test? (graph/test-value? module-of d)]
    (when from
      (mapcat (fn [{:keys [target role space range confidence]}]
                (let [to (when (:file target) (id-of [(:file target) (:key target)]))
                      e {:from from :to to :line (first range) :confidence confidence}]
                  (when (and to (not= from to))
                    (cons (assoc e :rel (if (= :call role) :calls :usage))
                          (when (and test? (= :value space) (not (str/includes? (:key target) "."))
                                     (not (test-file? (:file target))))
                            [(assoc e :rel :tests)])))))
              (:sites d)))))

(defn- merge-edges
  "One edge per (from, to, rel), first line and best grade; a `:usage` beside
   a `:calls` of the same pair is dropped."
  [candidates]
  (let [step (fn [[order m] {:keys [from to rel line confidence] :as e}]
               (let [k [from to rel]]
                 (if-let [old (m k)]
                   [order (assoc m k (assoc old :line (min line (:line old))
                                            :confidence (max confidence (:confidence old))))]
                   [(conj order k) (assoc m k e)])))
        [order m] (reduce step [[] {}] candidates)]
    (into [] (comp (remove (fn [[f t r]] (and (= :usage r) (m [f t :calls])))) (map m)) order)))

(defn edges
  "Every edge between two nodes of `files`."
  [files {:keys [id-of]}]
  (let [module-of (into {} (map (juxt :rel :module)) files)
        test-file? (into #{} (comp (filter :test-file?) (map :rel)) files)]
    (into []
          (mapcat (fn [{:keys [rel decls] :as f}]
                    (concat (import-edges id-of f)
                            (merge-edges (mapcat #(site-edges id-of test-file? module-of rel %) decls)))))
          files)))

;; =============================================================================
;; Coverage
;; =============================================================================

(defn- outcome [{:keys [local? target unresolved]}]
  (cond local? :local (:file target) :joined target :external :else unresolved))

(defn call-coverage
  "Every call site counted once, by what became of it:
   `{:call-sites :calls-joined :calls-external :calls-local
     :calls-no-name :calls-ambiguous :calls-unread-module :calls-not-found}`."
  [files]
  (let [calls (for [f files d (:decls f) s (:sites d) :when (= :call (:role s))] (outcome s))]
    (into {:call-sites (count calls)}
          (map (fn [[k n]] [(keyword (str "calls-" (name k))) n]))
          (merge {:joined 0 :external 0 :local 0} (frequencies calls)))))
