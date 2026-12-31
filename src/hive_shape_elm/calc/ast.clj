;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.ast
  "Pure walkers over the elm-syntax tree.

   The tree arrives as the JSON `Elm.Syntax.File.encode` produces, read into
   Clojure data. Everything here is a CALCULATION over that data: no file, no
   subprocess. The impure half is `boundary.elmast`.

   Two shapes recur and are worth naming once:

     a Node    `{:range [sl sc el ec] :value ...}`
     a variant `{:type \"function\" :function {...}}`

   Ranges are 1-based, and the end column is EXCLUSIVE."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

(defn node-range
  "The `[start-line start-col end-line end-col]` of a Node, or nil."
  [node]
  (when (map? node) (:range node)))

(defn node-value
  "A Node's payload."
  [node]
  (when (map? node) (:value node)))

(defn range->extent
  "A Node range -> hive-shape's `{:start-line n :end-line n}`."
  [[sl _ el _]]
  (when (and sl el) {:start-line sl :end-line el}))

(defn variant
  "The discriminator string of a tagged variant, e.g. \"function\"."
  [v]
  (when (map? v) (:type v)))

(defn payload
  "The body of a tagged variant, looked up under its own discriminator."
  [v]
  (when-let [t (variant v)] (get v (keyword t))))

;; =============================================================================
;; The file
;; =============================================================================

(defn module-name
  "The dotted module name a file declares, e.g. `Store.Null`."
  [file]
  (some->> (some-> file :moduleDefinition node-value payload :moduleName node-value)
           (str/join ".")))

(defn imports
  "Every imported module name a file declares, dotted, in source order."
  [file]
  (mapv (fn [i] (str/join "." (some-> i node-value :moduleName node-value)))
        (:imports file)))

(defn decl-name-node
  "The NAME NODE a declaration binds, or nil for one that binds nothing.

   The node, not the string, because its range is the declaration's def SITE.
   A declaration's own range starts at its doc comment or its type signature,
   several lines above the name it binds."
  [v]
  (let [p (payload v)]
    (case (variant v)
      "function" (some-> p :declaration node-value :name)
      "typeAlias" (:name p)
      "typedecl" (:name p)
      "port" (:name p)
      "infix" (:operator p)
      nil)))

(defn- decl-name
  "The name a declaration binds, as a string, or nil."
  [v]
  (some-> (decl-name-node v) node-value))

(defn- exposed-names
  "Every name a module's `exposing` clause lists, or `:all`."
  [file]
  (let [e (some-> file :moduleDefinition node-value payload :exposingList node-value)]
    (if (= "all" (variant e))
      :all
      (into #{}
            (keep (fn [x]
                    (let [v (node-value x)]
                      (or (some-> (payload v) :name)
                          (some-> (payload v) :function :name)))))
            (payload e)))))

(defn declarations
  "Every top-level declaration of `file`, as plain maps.

   `:tag` is elm-syntax's own discriminator, kept verbatim so the vocabulary
   and the tree cannot drift. `:line`/`:end-line` are the whole declaration,
   doc comment and signature included; `:name-line`/`:name-col`/`:name-end-col`
   are the name token alone, which is the def SITE and a different thing.

   A declaration binding no name, which at file scope is only `destructuring`,
   still appears, with `:name` blank."
  [file]
  (let [exposed (exposed-names file)]
    (mapv (fn [d]
            (let [v (node-value d)
                  [sl _ el _] (node-range d)
                  nn (decl-name-node v)
                  [nl nc _ nec] (node-range nn)
                  nm (or (node-value nn) "")]
              (cond-> {:tag (or (variant v) "unknown")
                       :name nm
                       :line sl
                       :end-line el
                       :range (node-range d)
                       :exported (boolean (or (= :all exposed) (contains? exposed nm)))
                       :test false}
                nl (assoc :name-line nl :name-col nc :name-end-col nec))))
          (:declarations file))))

(defn decl-at
  "The declaration `line` addresses among `decls` (as `declarations` answers
   them): `{:decl d}` when `line` lies in its HEAD, the lines from its first
   (doc comment or signature) through its name line; `{:body-of d}` when
   `line` lies after the name line; nil when no declaration covers `line`.

   A declaration that binds no name has a one-line head."
  [decls line]
  (let [head-end (fn [d] (max (:line d) (or (:name-line d) (:line d))))]
    (if-let [d (or (first (filter #(= line (:line %)) decls))
                   (first (filter #(<= (:line %) line (head-end %)) decls)))]
      {:decl d}
      (when-let [d (first (filter #(<= (:line %) line (:end-line %)) decls))]
        {:body-of d}))))

(defn shift-lines
  "`x` with every Node range moved `delta` lines up. Pure."
  [x delta]
  (clojure.walk/postwalk
   (fn [v]
     (if (and (map? v) (contains? v :value) (vector? (:range v)) (= 4 (count (:range v))))
       (let [[sl sc el ec] (:range v)]
         (assoc v :range [(- sl delta) sc (- el delta) ec]))
       v))
   x))

(defn fragment-tree
  "The tree of a module synthesized around a header-less fragment, reduced to
   the fragment: no module definition, no imports, every range relative to
   the fragment's first line. `header-lines` is how many lines the
   synthesized header occupies."
  [file header-lines]
  {:moduleDefinition nil
   :imports []
   :declarations (shift-lines (vec (:declarations file)) header-lines)
   :comments (filterv #(pos? (first (node-range %)))
                      (shift-lines (vec (:comments file)) header-lines))})

;; =============================================================================
;; References
;; =============================================================================

(defn- walk-nodes
  "Every Node map anywhere in `x`, depth first."
  [x]
  (cond
    (and (map? x) (contains? x :range) (contains? x :value))
    (cons x (mapcat walk-nodes (vals x)))

    (map? x) (mapcat walk-nodes (vals x))
    (sequential? x) (mapcat walk-nodes x)
    :else nil))

(defn references
  "Every `functionOrValue` site in `file`, with its range and module qualifier.

   AST-based, not lexical. A name inside a string or a comment is not a node,
   and a record field access is a different constructor, so neither is a hit.
   What this still cannot do is resolve WHICH declaration a bare name refers
   to when several modules expose it; `:module` carries the qualifier the
   source wrote, which is empty for an unqualified reference."
  [file]
  (into []
        (keep (fn [n]
                (let [v (node-value n)]
                  (when (= "functionOrValue" (variant v))
                    (let [p (payload v)
                          [sl sc el ec] (node-range n)
                          qualifier (str/join "." (:moduleName p))]
                      {:name (:name p)
                       :module qualifier
                       :line sl :col sc :end-line el :end-col ec})))))
        (walk-nodes file)))

(defn references-to
  "Every reference in `file` whose bare name is `nm`."
  [file nm]
  (filterv #(= nm (:name %)) (references file)))

;; =============================================================================
;; Custom types, for deriving the vocabulary from elm-syntax's own source
;; =============================================================================

(defn custom-types
  "Every `type X = A | B` declaration in `file`, as `{name [constructor ...]}`.

   This is what makes the Elm vocabulary DERIVED: run it over elm-syntax's own
   `Elm/Syntax/*.elm` and the answer is Elm's node universe, written by the
   library that defines it."
  [file]
  (into {}
        (keep (fn [d]
                (let [v (node-value d)]
                  (when (= "typedecl" (variant v))
                    (let [p (payload v)]
                      [(some-> p :name node-value)
                       (mapv #(some-> % node-value :name node-value)
                             (:constructors p))])))))
        (:declarations file)))
