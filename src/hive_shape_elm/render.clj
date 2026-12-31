;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.render
  "node -> Elm source text. Pure; no oracle, no file, no subprocess.

   elm-format aligns no run, so this is an ordinary recursive builder with no
   column bookkeeping. `render-kind` is a defmulti because the kind set is
   open at the edges."
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.calc.form :as form]))

(def ^:const indent-unit
  "One level of indentation. elm-format's is four spaces."
  "    ")

(defn indent
  "`s` with every non-blank line prefixed by `n` levels of `indent-unit`."
  [n s]
  (let [pad (apply str (repeat n indent-unit))]
    (->> (lines/split-lines* s)
         (map #(if (str/blank? %) % (str pad %)))
         (str/join "\n"))))

(defmulti render-kind
  "Render one node, dispatching on `:kind`. The extension point; the default
   emits the node's own `:src`."
  :kind)

(defmethod render-kind :default [node] (or (:src node) ""))

(defn- from-parts
  "A modelled kind's rendering: its parts through `calc.form`, unless the
   node says `:structured? false` or lacks a required part, in which case its
   `:src`.

   On a structured node the PARTS are authoritative and `:src` is not read:
   a changed part renders, and a changed `:src` alone does not."
  [node]
  (or (when-not (false? (:structured? node)) (form/render-parts node))
      (:src node)
      ""))

(defmethod render-kind :elm/fn [node] (from-parts node))

(defmethod render-kind :elm/type-alias [node] (from-parts node))

(defmethod render-kind :elm/custom-type [node] (from-parts node))

(defmethod render-kind :elm/port [node] (from-parts node))

(defn render
  "One node -> its source text. Total: an unrenderable node answers \"\"."
  [node]
  (cond
    (nil? node) ""
    (string? node) node
    (map? node) (render-kind node)
    :else ""))

(defn join-decls
  "Declarations joined the way elm-format leaves them: `separator-lines`
   blank lines between each."
  [decls]
  (str/join (apply str (repeat (inc lines/separator-lines) "\n"))
            (map render decls)))

(defn render-file
  "A file node -> its source text.

   Prefers the file's own `:src`. Reassembling a parsed file from its
   declarations DROPS everything the declarations do not carry: the module
   header, imports, comments and blank lines. Falling back to that only when
   there is no `:src` keeps the round trip byte-faithful for a parsed file
   while still answering for a built one."
  [file]
  (cond
    (nil? file) ""
    (string? file) file
    (some? (:src file)) (:src file)
    (seq (:decls file)) (lines/ensure-trailing-newline (join-decls (:decls file)))
    :else ""))
