;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.occurrences
  "Every place one declaration's NAME is written, off linked files. Pure.

   Reads the sites `calc.graph` resolved, so it cannot disagree with the
   index, and adds the places a name is written without being looked up: the
   definition, its signature, the exposing lists of the module and of its
   importers, and the module comment's `@docs`."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.graph :as graph]
            [hive-shape-elm.calc.scope :as scope]))

(defn short-name
  "`Outcome.Saved` -> `Saved`; an operator or a plain name is itself."
  [key]
  (if-let [[_ c] (re-matches #"[A-Z]\w*\.([A-Z]\w*)" key)] c key))

(defn- site
  "A RefSite over the name token that ENDS a written name: `Store.size` is
   spliced at `size`, and `(|=)` between its parentheses."
  [rel kind nm confidence [sl sc el ec]]
  (let [n (count nm)
        paren? (and (= sl el) (= (- ec sc) (+ n 2)) (not (re-matches #"\w+" nm)))
        end (if paren? (dec ec) ec)]
    {:file rel :line el :col (- end n) :end-col end :kind kind :text nm
     :confidence confidence}))

(defn- space-of [row] (:space row))

(defn- listed
  "The entries of an exposing list that name the declared `row`."
  [exposing {:keys [space name container]}]
  (when (and (sequential? exposing) (nil? container))
    (filter #(and (= space (:space %)) (= name (:name %))) exposing)))

(defn- own-sites
  "The definition and what the declaring module writes beside its uses."
  [{:keys [rel decls exposing docs]} {:keys [name key range container] :as row}]
  (concat [(site rel :def name 1.0 range)]
          (keep #(when (and (= key (:key %)) (:signature-range %))
                   (site rel :use name 1.0 (:signature-range %)))
                decls)
          (map #(site rel :use name 1.0 (:range %)) (listed exposing row))
          (when-not container
            (map #(site rel :use name 1.0 (:range %)) (filter #(= name (:name %)) docs)))))

(defn- import-sites
  "The entries of the import lists that name `row` of the file `home`."
  [home row {:keys [rel imports]}]
  (for [{:keys [found several grade exposing]} imports
        :let [confidence (cond (= home found) grade
                               (some #{home} several) (:ambiguous graph/grades))]
        :when confidence
        e (listed exposing row)]
    (site rel :use (:name row) confidence (:range e))))

(defn- possible?
  "True when an unresolved site may name `target`: two imports supply it, or
   the qualifier's module is several files and `home` is one of them."
  [target home several-modules {:keys [unresolved targets modules]}]
  (case unresolved
    :ambiguous (contains? targets target)
    :unread-module (boolean (some #(some #{home} (several-modules %)) modules))
    false))

(defn- use-sites
  "The sites of `file` that resolve to `target`, and those that may."
  [target exposed? row {:keys [rel decls imports]}]
  (let [several (into {} (keep (fn [i] (when (:several i) [(:module i) (:several i)]))) imports)]
    (for [d decls
          s (:sites d)
          :when (and (= (:name row) (:name s)) (= (space-of row) (:space s)))
          :let [confidence (cond
                             (= target (:target s)) (:confidence s)
                             (and exposed? (possible? target (:file target) several s))
                             (:ambiguous graph/grades))]
          :when confidence]
      (site rel :use (:name row) confidence (:range s)))))

(defn- record-constructor-row
  "A record alias is named as a type and as the function that builds it."
  [row]
  (when (:record? row) (assoc row :space :value)))

(defn occurrences
  "Every site of the declaration `key` of file `home`, the definition first,
   then by file and place; nil when `home` declares no such key."
  [files home key]
  (let [by-rel (into {} (map (juxt :rel identity)) files)
        file (by-rel home)
        row (first (filter #(= key (:key %)) (:declared file)))
        target {:file home :key key}
        exposed (when row (scope/restrict (scope/own-names (:declared file) identity) (:exposing file)))
        exposed? (= key (get-in exposed [(scope/spaces (:space row)) (:name row)]))]
    (when row
      (let [[d & more] (own-sites file row)]
        (into [d]
              (comp (distinct))
              (sort-by (juxt :file :line :col)
                       (concat more
                               (mapcat #(import-sites home row %) files)
                               (mapcat #(use-sites target exposed? row %) files)
                               (when-let [r (record-constructor-row row)]
                                 (mapcat #(use-sites target exposed? r %) files)))))))))

(defn mentions?
  "True when `source` holds `nm` as a whole word, comments included."
  [source nm]
  (boolean (re-find (re-pattern (str "(?<![A-Za-z0-9_])" (java.util.regex.Pattern/quote nm)
                                     "(?![A-Za-z0-9_])"))
                    (str/replace (str source) "\r" ""))))
