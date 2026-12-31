;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.sites
  "Every place a declaration NAMES something, off the elm-syntax tree. Pure.

   A site is

     {:space :value | :type | :op    which of Elm's namespaces is looked up
      :role  :call | :use | :pattern | :annotation | :update
      :name :qualifier               as written, \"\" for no qualifier
      :range [sl sc el ec]           the whole written name, qualifier included
      :local? true}                  bound by a parameter, a let or a pattern

   A constructor is a `:value`: Elm keeps constructors and functions in one
   namespace, told apart by the first letter.

   What is a CALL: the head of an application; the applied side of `|>` and
   `<|`; both sides of `>>` and `<<`; and every infix operator, a call of that
   operator. A name standing anywhere else is a `:use`. A call whose callee is
   not a name (a record field, a lambda, the result of another call) is a site
   with `:space :none` and `:callee` saying what stands there, so that calls
   can be counted without being invented.

   An infix operator's own position is not in the tree. Its site carries
   `:gap`, the range between its operands, and `place-operators` finds the
   token there in the source."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]))

(defn- node? [x] (and (map? x) (contains? x :range) (contains? x :value)))

(defn- dotted [parts] (str/join "." parts))

;; =============================================================================
;; What a pattern binds and names
;; =============================================================================

(defn pattern-vars
  "Every name the pattern Node `pat` binds, as a set."
  [pat]
  (letfn [(walk [x]
            (cond
              (node? x)
              (let [v (:value x) p (ast/payload v)]
                (case (ast/variant v)
                  "var" [(:value p)]
                  "as" (cons (some-> p :name :value) (walk (:pattern p)))
                  "record" (map :value (:value p))
                  (walk p)))
              (map? x) (mapcat walk (vals x))
              (sequential? x) (mapcat walk x)
              :else nil))]
    (into #{} (filter string?) (walk pat))))

(defn- name-end-range
  "The range of a dotted name written at the start of `[sl sc _ _]`."
  [[sl sc] qualifier nm]
  [sl sc sl (+ sc (count nm) (if (= "" qualifier) 0 (inc (count qualifier))))])

(defn pattern-sites
  "The constructors the pattern Node `pat` names."
  [pat]
  (cond
    (node? pat)
    (let [v (:value pat) p (ast/payload v)]
      (if (= "named" (ast/variant v))
        (let [q (dotted (-> p :qualified :moduleName))
              nm (-> p :qualified :name)]
          (cons {:space :value :role :pattern :name nm :qualifier q
                 :range (name-end-range (:range pat) q nm)}
                (mapcat pattern-sites (:patterns p))))
        (pattern-sites p)))
    (map? pat) (mapcat pattern-sites (vals pat))
    (sequential? pat) (mapcat pattern-sites pat)
    :else nil))

;; =============================================================================
;; Types
;; =============================================================================

(defn type-sites
  "Every type a type annotation names."
  [x]
  (cond
    (map? x)
    (concat (when-let [n (some-> x :typed :moduleNameAndName)]
              [{:space :type :role :annotation :name (-> n :value :name)
                :qualifier (dotted (-> n :value :moduleName)) :range (:range n)}])
            (mapcat type-sites (vals x)))
    (sequential? x) (mapcat type-sites x)
    :else nil))

;; =============================================================================
;; Expressions
;; =============================================================================

(declare expr-sites)

(defn- unparen [n]
  (if (= "parenthesized" (ast/variant (:value n))) (recur (ast/payload (:value n))) n))

(defn- impl-of [fv] (some-> (ast/payload fv) :declaration :value))

(defn- value-site
  [n bound role]
  (let [p (ast/payload (:value n))
        q (dotted (:moduleName p))]
    (cond-> {:space :value :role role :name (:name p) :qualifier q :range (:range n)}
      (and (= "" q) (contains? bound (:name p))) (assoc :local? true))))

(defn- op-site
  "`place` is `{:range r}`, or `{:gap r}` when only the operands are known."
  [op role place]
  (merge {:space :op :role role :name op :qualifier ""} place))

(defn- no-name-site [n callee]
  {:space :none :role :call :callee callee :range (:range n)})

(defn- applied-sites
  "The sites of an expression standing where a function is applied.

   `application?` says the application is a node of its own; otherwise the
   application is an operator's (`x |> f`), and an operand that already is a
   call (`x |> f a`) adds no second one."
  [node bound application?]
  (let [n (unparen node) v (:value n)]
    (case (ast/variant v)
      "functionOrValue" [(value-site n bound :call)]
      "prefixoperator" [(op-site (ast/payload v) :call {:range (:range n)})]
      ("application" "operatorapplication")
      (concat (when application? [(no-name-site n :call-result)]) (expr-sites n bound))
      "recordAccess" (cons (no-name-site n :record-field) (expr-sites n bound))
      "recordAccessFunction" [(no-name-site n :record-accessor)]
      "lambda" (cons (no-name-site n :lambda) (expr-sites n bound))
      (cons (no-name-site n :expression) (expr-sites n bound)))))

(defn- signature-sites [fv]
  (type-sites (some-> (ast/payload fv) :signature :value :typeAnnotation)))

(defn- function-sites
  "Signature, parameters and body of a `function` variant."
  [fv bound]
  (let [{:keys [arguments expression]} (impl-of fv)]
    (concat (signature-sites fv)
            (mapcat pattern-sites arguments)
            (expr-sites expression (into bound (mapcat pattern-vars) arguments)))))

(defn- let-names [decls]
  (into #{}
        (mapcat (fn [{v :value}]
                  (case (ast/variant v)
                    "function" [(some-> (impl-of v) :name :value)]
                    "destructuring" (pattern-vars (:pattern (ast/payload v)))
                    nil)))
        decls))

(defn- let-sites [{:keys [declarations expression]} bound]
  (let [inner (into bound (let-names declarations))]
    (concat (mapcat (fn [{v :value}]
                      (case (ast/variant v)
                        "function" (function-sites v inner)
                        "destructuring" (let [p (ast/payload v)]
                                          (concat (pattern-sites (:pattern p))
                                                  (expr-sites (:expression p) inner)))
                        nil))
                    declarations)
            (expr-sites expression inner))))

(defn- gap-between [{[_ _ el ec] :range} {[sl sc] :range}] [el ec sl sc])

(defn- operator-sites
  [{:keys [operator left right]} bound]
  (let [applied #(applied-sites % bound false)
        plain #(expr-sites % bound)
        [l r] (case operator
                "|>" [plain applied]
                "<|" [applied plain]
                (">>" "<<") [applied applied]
                [plain plain])]
    (concat (l left)
            [(op-site operator :call {:gap (gap-between left right)})]
            (r right))))

(defn expr-sites
  "Every site under `x`, an expression Node or anything holding some, with the
   names in `bound` local there."
  [x bound]
  (if-not (and (node? x) (map? (:value x)) (ast/variant (:value x)))
    (cond
      (map? x) (mapcat #(expr-sites % bound) (vals x))
      (sequential? x) (mapcat #(expr-sites % bound) x)
      :else nil)
    (let [v (:value x) p (ast/payload v)]
      (case (ast/variant v)
        "functionOrValue" [(value-site x bound :use)]
        "prefixoperator" [(op-site p :use {:range (:range x)})]
        "application" (concat (applied-sites (first p) bound true)
                              (mapcat #(expr-sites % bound) (rest p)))
        "operatorapplication" (operator-sites p bound)
        "recordUpdate" (let [{nm :value r :range} (:name p)]
                         (cons (cond-> {:space :value :role :update :name nm
                                        :qualifier "" :range r}
                                 (contains? bound nm) (assoc :local? true))
                               (expr-sites (:updates p) bound)))
        "lambda" (concat (mapcat pattern-sites (:patterns p))
                         (expr-sites (:expression p)
                                     (into bound (mapcat pattern-vars) (:patterns p))))
        "case" (concat (expr-sites (:expression p) bound)
                       (mapcat (fn [{:keys [pattern expression]}]
                                 (concat (pattern-sites pattern)
                                         (expr-sites expression (into bound (pattern-vars pattern)))))
                               (:cases p)))
        "let" (let-sites p bound)
        (expr-sites p bound)))))

;; =============================================================================
;; Declarations
;; =============================================================================

(defn- blank-comments
  "`s` with every comment overwritten by spaces, so columns stay."
  [s]
  (str/replace s #"--[^\n]*|\{-(?s:.*?)-\}" #(str/replace % #"[^\n]" " ")))

(defn- operator-range
  "Where the operator `op` stands in the gap `[el ec sl sc]` of `ls`, a vector
   of lines; the character after the gap when it is not found."
  [ls op [el ec sl sc]]
  (let [text (->> (range el (inc sl))
                  (map (fn [n]
                         (let [l (nth ls (dec n) "")
                               to (if (= n sl) (min (count l) (dec sc)) (count l))
                               from (if (= n el) (min to (dec ec)) 0)]
                           (subs l from to))))
                  (str/join "\n")
                  blank-comments)]
    (if-let [i (str/index-of text op)]
      (let [before (subs text 0 i)
            down (count (filter #{\newline} before))
            line (+ el down)
            col (if (zero? down) (+ ec i) (- (count before) (str/last-index-of before "\n")))]
        [line col line (+ col (count op))])
      [sl sc sl (inc sc)])))

(defn place-operators
  "`sites` with each `:gap` replaced by the operator's own `:range` in `ls`."
  [ls sites]
  (mapv (fn [{:keys [gap name] :as s}]
          (if gap (-> s (dissoc :gap) (assoc :range (operator-range ls name gap))) s))
        sites))

(defn decl-sites
  "Every site inside one top-level declaration Node, in source order."
  [decl]
  (let [v (:value decl) p (ast/payload v)]
    (vec
     (case (ast/variant v)
       "function" (function-sites v #{})
       "destructuring" (concat (pattern-sites (:pattern p)) (expr-sites (:expression p) #{}))
       "infix" [{:space :value :role :use :name (-> p :function :value) :qualifier ""
                 :range (-> p :function :range)}]
       "port" (type-sites (:typeAnnotation p))
       "typeAlias" (type-sites (:typeAnnotation p))
       "typedecl" (type-sites (:constructors p))
       nil))))
