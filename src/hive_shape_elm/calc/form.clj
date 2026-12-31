;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.form
  "Declarations as FORM DATA: elm-syntax tree + source lines -> parts, and
   parts -> Elm source in elm-format's layout. Pure.

   Parts, per kind:

     :elm/fn           :name :arguments [pattern] :body
                       optional :documentation :signature
     :elm/type-alias   :name :generics [name] :type-annotation
                       optional :documentation
     :elm/custom-type  :name :generics [name] :constructors [{:name :arguments}]
                       optional :documentation
     :elm/port         :name :type-annotation

   A pattern, a type annotation and a function body are SOURCE TEXT, not an
   expression model. A multi-line part is stored with its continuation lines
   relative to the part's own first column; a body is stored one indentation
   level out.

   `parts-of` answers nil for a declaration it cannot cut into parts;
   `render-parts` answers nil for a node missing a required part."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]))

(def ^:const indent-width
  "elm-format's indentation step."
  4)

(defn- pad [n] (apply str (repeat n \space)))

(defn split-lines*
  "`s` -> its lines, keeping a trailing empty line."
  [s]
  (str/split (str s) #"\n" -1))

(defn place
  "`s` with every non-blank continuation line prefixed by `n` spaces."
  [s n]
  (let [[h & t] (split-lines* s)
        p (pad n)]
    (str/join "\n" (cons h (map #(if (str/blank? %) % (str p %)) t)))))

(defn dedent-tail
  "`s` with `n` leading spaces removed from every continuation line, or nil
   when a continuation line is neither empty nor indented by `n`."
  [s n]
  (let [[h & t] (split-lines* s)
        p (pad n)]
    (when (every? #(or (= "" %) (str/starts-with? % p)) t)
      (str/join "\n" (cons h (map #(if (= "" %) "" (subs % n)) t))))))

(defn slice-range
  "The text a Node range `[sl sc el ec]` (1-based, end column exclusive)
   covers in `ls`, a vector of lines; nil when the range lies outside `ls`."
  [ls [sl sc el ec]]
  (when (and (pos-int? sl) (pos-int? el) (<= sl el (count ls))
             (pos-int? sc) (pos-int? ec))
    (let [seg (subvec ls (dec sl) el)
          seg (update seg (dec (count seg)) #(subs % 0 (min (count %) (dec ec))))
          seg (update seg 0 #(subs % (min (count %) (dec sc))))]
      (str/join "\n" seg))))

(defn text-at
  "The text of `node` in `ls`, continuation lines relative to its first
   column; nil when it cannot be cut that way."
  [ls node]
  (when-let [[_ sc :as r] (ast/node-range node)]
    (some-> (slice-range ls r) (dedent-tail (dec sc)))))

(defn block-at
  "Lines `[a, b]` of `ls`, one indentation level out, or nil when a line is
   neither empty nor indented at least one level."
  [ls a b]
  (when (and (pos-int? a) (<= a b (count ls)))
    (let [t (subvec ls (dec a) b)
          p (pad indent-width)]
      (when (every? #(or (= "" %) (str/starts-with? % p)) t)
        (str/join "\n" (map #(if (= "" %) "" (subs % indent-width)) t))))))

(defn- complete
  "`m` when none of the `required` keys is nil, else nil."
  [m required]
  (when (every? #(some? (get m %)) required) m))

(defn- doc-of [p] (some-> p :documentation ast/node-value))

;; =============================================================================
;; Promote
;; =============================================================================

(defmulti parts-by-tag
  "The parts of one declaration variant `v`, dispatching on elm-syntax's
   tag. `end-line` is the declaration's last line."
  (fn [_ls v _end-line] (ast/variant v)))

(defmethod parts-by-tag :default [_ _ _] nil)

(defmethod parts-by-tag "function" [ls v end-line]
  (let [p (ast/payload v)
        sig (some-> p :signature ast/node-value)
        impl (some-> p :declaration ast/node-value)
        nm (some-> impl :name ast/node-value)
        name-line (first (ast/node-range (:name impl)))]
    (when (and nm name-line
               (or (nil? sig) (= nm (some-> sig :name ast/node-value))))
      (let [args (mapv #(text-at ls %) (:arguments impl))]
        (when (every? some? args)
          (complete (cond-> {:name nm
                             :arguments args
                             :body (block-at ls (inc name-line) end-line)}
                      (doc-of p) (assoc :documentation (doc-of p))
                      sig (assoc :signature (text-at ls (:typeAnnotation sig))))
                    (cond-> [:name :body] sig (conj :signature))))))))

(defmethod parts-by-tag "typeAlias" [ls v _]
  (let [p (ast/payload v)]
    (complete (cond-> {:name (some-> p :name ast/node-value)
                       :generics (mapv ast/node-value (:generics p))
                       :type-annotation (text-at ls (:typeAnnotation p))}
                (doc-of p) (assoc :documentation (doc-of p)))
              [:name :type-annotation])))

(defn- constructor-of [ls c]
  (let [cv (ast/node-value c)
        args (mapv #(text-at ls %) (:arguments cv))]
    (when (every? some? args)
      (complete {:name (some-> cv :name ast/node-value) :arguments args} [:name]))))

(defmethod parts-by-tag "typedecl" [ls v _]
  (let [p (ast/payload v)
        cs (mapv #(constructor-of ls %) (:constructors p))]
    (when (and (seq cs) (every? some? cs))
      (complete (cond-> {:name (some-> p :name ast/node-value)
                         :generics (mapv ast/node-value (:generics p))
                         :constructors cs}
                  (doc-of p) (assoc :documentation (doc-of p)))
                [:name]))))

(defmethod parts-by-tag "port" [ls v _]
  (let [p (ast/payload v)]
    (complete {:name (some-> p :name ast/node-value)
               :type-annotation (text-at ls (:typeAnnotation p))}
              [:name :type-annotation])))

(defn parts-of
  "The parts of declaration Node `d`, cut from `ls`, the source's lines as a
   vector; nil when its kind has no parts model or a part cannot be cut."
  [ls d]
  (parts-by-tag ls (ast/node-value d) (nth (ast/node-range d) 2 nil)))

;; =============================================================================
;; Render
;; =============================================================================

(defn- multi-line? [s] (str/includes? (str s) "\n"))

(defn- indented
  "`s` one indentation level in, first line included."
  [s]
  (str (pad indent-width) (place s indent-width)))

(defn- doc-prefix [{:keys [documentation]}]
  (if documentation (str documentation "\n") ""))

(defn- annotated
  "`head : t`, or `head :` with `t` one level in below it when `t` spans
   lines."
  [head t]
  (if (multi-line? t)
    (str head " :\n" (indented t))
    (str head " : " t)))

(defn- words [head xs] (str/join " " (cons head xs)))

(defn- render-constructor
  "One constructor, relative to its own first column. Arguments go one per
   line, two columns in, when any of them spans lines."
  [{:keys [name arguments]}]
  (if (some multi-line? arguments)
    (apply str name (map #(str "\n  " (place % 2)) arguments))
    (words name arguments)))

(defmulti render-parts
  "Parts -> Elm source text, dispatching on `:kind`; nil when `node` lacks a
   required part."
  :kind)

(defmethod render-parts :default [_] nil)

(defmethod render-parts :elm/fn [{:keys [name arguments body signature] :as n}]
  (when (and (string? name) (string? body)
             (or (nil? signature) (string? signature))
             (every? string? arguments))
    (str (doc-prefix n)
         (when signature (str (annotated name signature) "\n"))
         (words name arguments) " =\n"
         (indented body))))

(defmethod render-parts :elm/type-alias [{:keys [name generics type-annotation] :as n}]
  (when (and (string? name) (string? type-annotation) (every? string? generics))
    (str (doc-prefix n)
         "type alias " (words name generics) " =\n"
         (indented type-annotation))))

(defmethod render-parts :elm/custom-type [{:keys [name generics constructors] :as n}]
  (when (and (string? name) (seq constructors) (every? string? generics)
             (every? #(and (string? (:name %)) (every? string? (:arguments %))) constructors))
    (str (doc-prefix n)
         "type " (words name generics) "\n"
         (str/join "\n"
                   (map-indexed (fn [i c]
                                  (str (pad indent-width) (if (zero? i) "= " "| ")
                                       (place (render-constructor c) (+ 2 indent-width))))
                                constructors)))))

(defmethod render-parts :elm/port [{:keys [name type-annotation]}]
  (when (and (string? name) (string? type-annotation))
    (annotated (str "port " name) type-annotation)))

(def part-keys
  "Every key a kind's parts may occupy."
  [:documentation :signature :arguments :body :generics :type-annotation :constructors])
