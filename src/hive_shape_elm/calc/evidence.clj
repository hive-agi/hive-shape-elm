;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.evidence
  "Elm type annotations and expression bodies -> the kernel's two shapes.

   PURE over elm-syntax node data: nothing here parses, formats or shells out.
   A type annotation becomes one malli function schema, an expression becomes
   a Clojure-shaped form, and anything the fragment does not carry is a
   refusal with the construct named, never a partial answer.

   Elm writes a signature on its own line, DETACHED from the equation, but
   elm-syntax reattaches the two: a `function` declaration node carries
   `:signature` beside `:declaration`, so both primitives read one node."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]))

;; ---------------------------------------------------------------- types

(def type-spellings
  "Elm scalar type names with a malli scalar, the whole mapped vocabulary.

   `Int` is `:int`, which the kernel reads as Nat in its v1 embedding, and
   `Float` is `:double`. Elm's `Char` has no malli scalar and is deliberately
   absent: an unmapped spelling must be NAMED, not silently widened."
  {"Int" :int
   "Bool" :boolean
   "Float" :double
   "String" :string})

(def container-spellings
  "Elm type constructors with a malli container head."
  {"List" :vector
   "Maybe" :maybe})

(defn scalar-schema
  "An Elm type NAME -> the malli scalar it maps to, or nil. Pure and total."
  [name]
  (get type-spellings (str name)))

(declare spell)

(defn- spell-arg
  "One argument of an applied type constructor, parenthesised when compound."
  [node]
  (let [s (spell node)]
    (if (str/includes? s " ") (str "(" s ")") s)))

(defn- spell-typed
  [p]
  (let [{:keys [moduleName name]} (ast/node-value (:moduleNameAndName p))
        head (str/join "." (conj (vec moduleName) name))]
    (if (seq (:args p))
      (str/join " " (cons head (map spell-arg (:args p))))
      head)))

(defn- spell-field
  [f]
  (let [v (ast/node-value f)]
    (str (ast/node-value (:name v)) " : " (spell (:typeAnnotation v)))))

(defn spell
  "A type annotation NODE -> the Elm spelling of the type it states.

   Total: a shape with no rendering here spells as its own elm-syntax
   discriminator, which still names what was lost."
  [node]
  (let [v (ast/node-value node)
        p (ast/payload v)]
    (case (ast/variant v)
      "typed" (spell-typed p)
      "generic" (str (:value p))
      "unit" "()"
      "tupled" (str "( " (str/join ", " (map spell (:values p))) " )")
      "record" (str "{ " (str/join ", " (map spell-field (:value p))) " }")
      "function" (str (spell (:left p)) " -> " (spell (:right p)))
      (str (or (ast/variant v) "unknown")))))

(defn type-schema
  "A type annotation NODE -> `[schema unmapped]`.

   `unmapped` names every spelling that became `:any`, so a widened slot is
   always reported: `[:cat :any]` generates and catches nothing."
  [node]
  (let [v (ast/node-value node)
        p (ast/payload v)]
    (if (= "typed" (ast/variant v))
      (let [{:keys [moduleName name]} (ast/node-value (:moduleNameAndName p))
            args (:args p)]
        (cond
          (and (empty? moduleName) (empty? args) (scalar-schema name))
          [(scalar-schema name) []]

          (and (empty? moduleName) (= 1 (count args)) (container-spellings name))
          (let [[s u] (type-schema (first args))]
            [[(container-spellings name) s] u])

          :else [:any [(spell node)]]))
      [:any [(spell node)]])))

(defn annotation-spine
  "A type annotation NODE -> `[param-nodes result-node]`.

   Elm curries: `Int -> Int -> Int` is a right-nested arrow, two parameters
   and a result, not a function returning a function."
  [node]
  (loop [n node params []]
    (let [v (ast/node-value n)]
      (if (= "function" (ast/variant v))
        (let [p (ast/payload v)]
          (recur (:right p) (conj params (:left p))))
        [params n]))))

(defn contract-of
  "An elm-syntax declaration NODE -> a Contract, or nil.

   nil for a declaration that is not a function and for a function with no
   type annotation: Elm permits an unannotated declaration, and nil is the
   honest answer rather than a fabricated signature."
  [node]
  (let [v (ast/node-value node)]
    (when (= "function" (ast/variant v))
      (when-let [sig (:signature (ast/payload v))]
        (let [[params ret] (annotation-spine (:typeAnnotation (ast/node-value sig)))
              mapped (mapv type-schema (conj params ret))]
          {:schema [:=> (into [:cat] (map first) (pop mapped)) (first (peek mapped))]
           :unmapped (into [] (mapcat second) mapped)
           :arity (count params)})))))

;; ------------------------------------------------------------- lowering

(def operator-heads
  "Elm infix operators, and the kernel head each lowers to.

   `//` is Elm's integer division, so it is `quot`. `>` and `>=` lower
   unchanged because the kernel normalises them into swapped `<` and `<=`.
   `/=` and `/` lower to heads the kernel REFUSES BY NAME, `:inequality` and
   `:ratio-division`, which is a better answer than a generic refusal here."
  {"+" '+
   "-" '-
   "*" '*
   "//" 'quot
   "<" '<
   "<=" '<=
   ">" '>
   ">=" '>=
   "==" '==
   "/=" '!=
   "/" '/})

(def integer-calls
  "Elm's integer remainder functions, and the kernel head each lowers to.

   Both become `rem`, with their arguments swapped: Elm spells the divisor
   first, `modBy 2 n`. `remainderBy d x` IS `rem` for every integer, both
   being the truncated remainder. `modBy d x` is the floored one, so the two
   part company on a negative dividend; they agree on every value the kernel
   can hold, because the kernel reads `:int` as Nat."
  {"modBy" 'rem
   "remainderBy" 'rem})

(defn- unsupported
  [construct]
  {:error :unsupported-construct :construct construct})

(defn- refusal
  "The first refusal among `xs`, or nil. A lowered form is never a map."
  [xs]
  (some #(when (and (map? %) (:error %)) %) xs))

(defn- argument-symbol
  "One equation argument NODE -> its symbol, or nil when it is a pattern."
  [node]
  (let [v (ast/node-value node)]
    (when (= "var" (ast/variant v))
      (symbol (str (:value (ast/payload v)))))))

(defn expression-form
  "An elm-syntax EXPRESSION node -> the kernel-surface form, or a refusal.

   `self` is the declaring name, so a call of it is recursion. Every other
   call, and every construct outside the fragment (let, case, lambda, pipes,
   records, strings, negation), is `{:error :unsupported-construct}` with the
   construct named. Never a partial form."
  [node self]
  (let [v (ast/node-value node)
        p (ast/payload v)]
    (case (ast/variant v)
      "parenthesized" (expression-form p self)
      "integer" (long p)
      "hex" (long p)

      "functionOrValue"
      (if (seq (:moduleName p))
        (unsupported (str (str/join "." (:moduleName p)) "." (:name p)))
        (symbol (str (:name p))))

      "operatorapplication"
      (if-let [h (operator-heads (:operator p))]
        (let [l (expression-form (:left p) self)
              r (expression-form (:right p) self)]
          (or (refusal [l r]) (list h l r)))
        (unsupported (str (:operator p))))

      "ifBlock"
      (let [c (expression-form (:clause p) self)
            a (expression-form (:then p) self)
            b (expression-form (:else p) self)]
        (or (refusal [c a b]) (list 'if c a b)))

      "application"
      (let [[head & args] p
            hv (ast/node-value head)
            hp (ast/payload hv)
            named (when (and (= "functionOrValue" (ast/variant hv))
                             (empty? (:moduleName hp)))
                    (str (:name hp)))]
        (cond
          (nil? named) (unsupported "application")

          (= named self)
          (let [as (mapv #(expression-form % self) args)]
            (or (refusal as) (apply list (symbol named) as)))

          (integer-calls named)
          (if (= 2 (count args))
            (let [d (expression-form (first args) self)
                  x (expression-form (second args) self)]
              (or (refusal [d x]) (list (integer-calls named) x d)))
            (unsupported named))

          :else (unsupported named)))

      (unsupported (str (or (ast/variant v) "unknown"))))))

(defn lowering-of
  "An elm-syntax declaration NODE -> a Lowering, or `{:error ...}`."
  [node]
  (let [v (ast/node-value node)]
    (if-not (= "function" (ast/variant v))
      {:error :not-a-function-declaration}
      (let [decl (ast/node-value (:declaration (ast/payload v)))
            self (str (ast/node-value (:name decl)))
            params (mapv argument-symbol (:arguments decl))]
        (if (some nil? params)
          (unsupported "pattern-argument")
          (let [body (expression-form (:expression decl) self)]
            (if (and (map? body) (:error body))
              body
              {:name (symbol self) :params params :body body})))))))
