;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.ids
  "Declaration ids: minting, reading and the uniqueness guarantee.

       <module>/<name>        Store/save, Store.Null/save
       <id>~2                 a later holder of a taken id

   NO container segment, unlike the Rust tier. Elm has no impl blocks, no
   trait implementations and no methods, so a module's declarations are a flat
   namespace and the module alone qualifies them. The counterexample the Rust
   scheme exists for still bites here, one level up: `save` is declared in both
   `Store` and `Store.Null`, so a bare name is still not an address."
  (:require [clojure.string :as str]))

(def ^:const module-sep "/")
(def ^:const dup-sep "~")

(defn mint
  "`module` and `name` -> the id."
  [module name]
  (str module module-sep name))

(defn parse
  "An id -> `{:module :name}`, or nil when it is not one.

   A `~n` ordinal is positional bookkeeping and parses away."
  [id]
  (let [s (str id)
        i (str/index-of s module-sep)]
    (when i
      (let [n (subs s (inc i))
            n (if-let [j (str/index-of n dup-sep)] (subs n 0 j) n)]
        {:module (subs s 0 i) :name n}))))

(defn module-of-path
  "A source path relative to a root -> the Elm module it declares.

   `src/Store/Null.elm` -> `Store.Null`. A leading source directory is dropped
   because Elm module names are relative to it, not to the project root."
  [rel-path source-dirs]
  (let [p (str/replace (str rel-path) #"\.elm$" "")
        p (reduce (fn [acc d]
                    (let [d (str (str/replace d #"^\./" "") "/")]
                      (if (str/starts-with? acc d) (subs acc (count d)) acc)))
                  p
                  (or (seq source-dirs) ["src"]))]
    (str/replace p "/" ".")))

(defn uniquify
  "Give every declaration in `decls` an id nothing else in `decls` holds.

   The FIRST holder keeps its id; later holders take `~2`, `~3` in source
   order. Postcondition: `(unique? (uniquify decls))`."
  [decls]
  (first
   (reduce (fn [[out seen] d]
             (let [id (:id d)
                   n (get seen id 0)]
               [(conj out (assoc d :id (if (zero? n) id (str id dup-sep (inc n)))))
                (assoc seen id (inc n))]))
           [[] {}]
           decls)))

(defn unique?
  "True when no two declarations in `decls` share an id."
  [decls]
  (let [ids (map :id decls)]
    (= (count ids) (count (set ids)))))
