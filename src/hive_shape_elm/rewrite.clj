;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.rewrite
  "The pattern half of a structural rewrite: one Elm DECLARATION whose
   placeholders become holes. The matching itself is hive-shape's.

   A placeholder is any identifier matching `__[a-z][a-zA-Z0-9_]*`. Elm
   identifiers never start with an underscore, so the spelling cannot collide
   with real code. It must stand for a whole PART of the declaration
   (`calc.form`): a function's name, one parameter, its body, its annotation.

   Bodies are source text in this tier, not an expression model, so a pattern
   that is an expression, or a placeholder inside a longer body, could never
   match. Both are refused by name; an empty answer would read as `nothing to
   rewrite`.

   A declaration that states a signature or a doc comment the pattern does not
   name is no match (`:stated`), because the template would drop them."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-shape-elm.calc.form :as form]
            [hive-shape-elm.parse :as parse]))

(def placeholder
  #"__([a-z][a-zA-Z0-9_]*)")

(def ^:private stand-in
  "What a placeholder is parsed as: a legal Elm name no source holds."
  "hiveHole_")

(defn holes
  "Every placeholder in `snippet`, as keywords, without the underscores."
  [snippet]
  (into #{} (map (comp keyword second)) (re-seq placeholder snippet)))

(defn- with-holes
  "`parts` with each text that is exactly one stand-in as the hole `?name`."
  [parts]
  (walk/postwalk (fn [x]
                   (if-let [[_ n] (when (string? x)
                                    (re-matches (re-pattern (str stand-in "(\\w+)")) x))]
                     (symbol (str "?" n))
                     x))
                 parts))

(defn- leftover?
  "True when a text still holds a stand-in beside other text."
  [parts]
  (boolean (some #(and (string? %) (str/includes? % stand-in))
                 (tree-seq coll? seq parts))))

(defn- refuse [error reason] {:error error :reason reason})

(defn- read-declaration
  [snippet]
  (let [p (parse/parse (str/trim (str/replace snippet placeholder (str stand-in "$1"))))
        [d & more] (remove :container (:decls p))]
    (cond
      (= :elmast/no-toolchain (:error p)) p

      (or (:error p) (nil? d) (not (:fragment? p)))
      (refuse :pattern/not-a-declaration
              (str "an Elm pattern is one declaration with __holes, and this is none. A"
                   " function body is source text in this tier, so an expression has nothing"
                   " to match; use rename-symbol for a name, write-form for a body"))

      (seq more)
      (refuse :pattern/several-declarations "a pattern is ONE declaration")

      (not (:structured? d))
      (refuse :pattern/unstructured
              "this declaration has no parts to match; write it the way elm-format does")

      :else
      (let [parts (with-holes (select-keys d (into [:kind :name :stated] form/part-keys)))]
        (if (leftover? parts)
          (refuse :pattern/partial-hole
                  (str "a placeholder stands for a whole part (a name, a parameter, the body, the"
                       " annotation), not for a piece of one"))
          {:node parts :role :decl :holes (holes snippet)})))))

(defn pattern
  "Read `snippet` as form data with holes, answering a PatternAnswer.

   Blank or non-string input is refused as a VALUE: a pattern that matches
   everything gates nothing."
  [snippet _opts]
  (cond
    (not (string? snippet))
    (refuse :pattern/not-source (str "expected a source string, got " (type snippet)))

    (str/blank? snippet)
    (refuse :pattern/blank "a blank snippet would match everything, which gates nothing")

    :else (read-declaration snippet)))
