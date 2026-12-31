;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.summary
  "One parsed file, reduced to what index and refs read. Pure.

   A tree is some twenty times its source, so a root's files are summarised
   one by one and the trees dropped.

     {:module :header-range :exposing :imports :declared :docs
      :decls [{:tag :key :name :line :end-line :name-range :sites [...]}]}

   `:key` is the name half of the declaration's id (`calc.scope`)."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.form :as form]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.calc.scope :as scope]
            [hive-shape-elm.calc.sites :as sites]))

(defn- one-line [s] (some-> s (str/replace #"\s+" " ") str/trim))

(defn- doc-text
  "A doc comment's own text, without its marks; nil when there is none."
  [p]
  (some-> p :documentation ast/node-value
          (str/replace #"^\{-\|?" "") (str/replace #"-\}$" "")
          str/trim not-empty))

(defn- annotation-of
  "The type annotation Node a declaration is written with, or nil."
  [v]
  (let [p (ast/payload v)]
    (case (ast/variant v)
      "function" (-> p :signature :value :typeAnnotation)
      "port" (:typeAnnotation p)
      nil)))

(defn- result-type
  "The site of the type an annotation ends in, past every `->`."
  [node]
  (let [v (ast/node-value node)]
    (if (= "function" (ast/variant v))
      (recur (:right (ast/payload v)))
      (when (= "typed" (ast/variant v)) (first (sites/type-sites node))))))

(defn- body-head
  "The value site a parameterless function's body applies, or nil."
  [v]
  (let [{:keys [arguments expression]} (-> (ast/payload v) :declaration :value)]
    (when (and (= "function" (ast/variant v)) (empty? arguments))
      (first (filter #(= :value (:space %)) (sites/expr-sites expression #{}))))))

(defn- constructor-row [c]
  (let [{{nm :value r :range} :name args :arguments} (ast/node-value c)
        [sl _ el _] (ast/node-range c)]
    {:name nm :name-range r :line sl :end-line el :arity (count args)}))

(defn- decl-row [ls d]
  (let [v (ast/node-value d) p (ast/payload v)
        {nm :value nr :range} (ast/decl-name-node v)
        [sl _ el _] (ast/node-range d)
        annotation (annotation-of v)
        signed (-> p :signature :value :name :range)]
    (cond-> {:tag (ast/variant v) :key (or nm "") :name (or nm "")
             :line sl :end-line el :name-range nr
             :arity (count (-> p :declaration :value :arguments))
             :sites (sites/place-operators ls (sites/decl-sites d))}
      signed (assoc :signature-range signed)
      annotation (assoc :signature (one-line (form/slice-range ls (ast/node-range annotation)))
                        :result (result-type annotation))
      (and (nil? annotation) (body-head v)) (assoc :head (body-head v))
      (doc-text p) (assoc :doc (doc-text p))
      (= "typedecl" (ast/variant v)) (assoc :constructors (mapv constructor-row (:constructors p))))))

(defn docs-sites
  "The names the module's doc comment lists after `@docs`, each with its
   range: `elm make` of a package fails when one of them is not exposed."
  [tree]
  (let [header-end (nth (ast/node-range (:moduleDefinition tree)) 2 0)
        first-decl (or (some-> tree :declarations first ast/node-range first) Long/MAX_VALUE)
        doc (first (filter (fn [c]
                             (and (str/starts-with? (str (ast/node-value c)) "{-|")
                                  (<= header-end (first (ast/node-range c)) first-decl)))
                           (:comments tree)))
        [top] (ast/node-range doc)]
    (vec
     (when doc
       (for [[i line] (map-indexed vector (lines/split-lines* (ast/node-value doc)))
             :when (str/starts-with? (str/triml line) "@docs")
             :let [m (re-matcher #"[A-Za-z][A-Za-z0-9_]*" line)
                   from (+ 5 (str/index-of line "@docs"))]
             [s e nm] (loop [acc []]
                        (if (.find m) (recur (conj acc [(.start m) (.end m) (.group m)])) acc))
             :when (>= s from)
             :let [line-no (+ top i)]]
         {:name nm :range [line-no (inc s) line-no (inc e)]})))))

(defn summarise
  "`source` and its elm-syntax `tree` -> the summary in the ns doc."
  [source tree]
  (let [ls (vec (lines/split-lines* source))]
    {:module (or (ast/module-name tree) "")
     :header-range (ast/node-range (:moduleDefinition tree))
     :exposing (scope/module-exposing tree)
     :imports (scope/import-entries tree)
     :declared (scope/declared tree)
     :docs (docs-sites tree)
     :decls (mapv #(decl-row ls %) (:declarations tree))}))
