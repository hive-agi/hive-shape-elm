;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.constructor
  "The constructors of a custom type, Elm's one kind of member: where each
   stands, and the type's lines with one replaced, added or removed. Pure.

   elm-format gives every constructor its own line, the first after `=` and
   the rest after `|`. A constructor is addressed by the line its name is on;
   one that shares a line with another, or with `type`, has no line of its
   own and is not addressable."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.lines :as lines]))

(def ^:private lead #"^\s*[=|]\s*")

(defn constructors
  "Every addressable constructor of the file `tree`:
   `{:container :name :line :end-line :name-range :first? :only?}`."
  [tree]
  (for [d (:declarations tree)
        :let [v (ast/node-value d)]
        :when (= "typedecl" (ast/variant v))
        :let [{:keys [name constructors]} (ast/payload v)
              starts (frequencies (cons (first (ast/node-range name))
                                        (map (comp first ast/node-range) constructors)))]
        [i c] (map-indexed vector constructors)
        :let [[sl _ el _] (ast/node-range c)
              nm (:name (ast/node-value c))]
        :when (= 1 (starts sl))]
    {:container (ast/node-value name) :name (ast/node-value nm)
     :line sl :end-line el :name-range (ast/node-range nm)
     :first? (zero? i) :only? (= 1 (count constructors))}))

(defn at
  "The constructor whose own line is `line`, or nil."
  [tree line]
  (first (filter #(= line (:line %)) (constructors tree))))

(defn- laid-out
  "Constructor text `s`, with or without its `=` or `|`, as elm-format lays it
   out behind `mark`."
  [mark s]
  (let [[h & t] (lines/split-lines* (str/replace (str/trimr s) #"^\n+" ""))]
    (str/join "\n" (cons (str "    " mark " " (str/replace (str/triml h) lead "")) t))))

(defn- mark-of [{:keys [first?]}] (if first? "=" "|"))

(defn replace-in
  "`source` with constructor `c` replaced by `text`."
  [source {:keys [line end-line] :as c} text]
  (lines/splice source line end-line (laid-out (mark-of c) text)))

(defn insert-after
  "`source` with `text` as a new constructor after `c`."
  [source {:keys [end-line]} text]
  (lines/splice source (inc end-line) end-line (laid-out "|" text)))

(defn delete-from
  "`source` without constructor `c`; the next one takes over the `=`. A type's
   only constructor is refused: Elm has no custom type without one."
  [source {:keys [line end-line first? only? name container]}]
  (cond
    only? {:error :edit/only-constructor
           :reason (str "`" name "` is the only constructor of `" container
                        "`, and a custom type needs one; delete the type instead")}
    first? (let [next-line (inc end-line)
                 text (lines/slice source next-line next-line)]
             (lines/splice source line next-line (str/replace-first text "|" "=")))
    :else (lines/splice source line end-line nil)))

(defn fragment
  "Text that is one constructor's own lines, as a whole `type` declaration
   that parses, or nil when it does not open with `=` or `|`."
  [text]
  (when (re-find lead (str text))
    (str "type Fragment\n" (str/replace-first text #"[=|]" "="))))
