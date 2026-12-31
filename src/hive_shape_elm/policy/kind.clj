;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.policy.kind
  "elm-syntax tag -> the tier's kind. A POLICY: pure, but it encodes a choice.

   Kinds are the tier's vocabulary, tags are elm-syntax's; this is the one
   place the two meet. The mapping is total over `vocab/declaration-tags` and
   `unmapped` is the gate on it. An unknown tag answers `:elm/unknown`, never
   nil."
  (:require [hive-shape-elm.vocab :as vocab]))

(def ^:private by-tag
  {"function" :elm/fn
   "typeAlias" :elm/type-alias
   "typedecl" :elm/custom-type
   "port" :elm/port
   "infix" :elm/infix
   "destructuring" :elm/destructuring})

(defn tag->kind
  "An elm-syntax discriminator -> the tier's kind, or `:elm/unknown`."
  [tag]
  (get by-tag (str tag) :elm/unknown))

(def kinds
  "Every kind this policy can produce, excluding `:elm/unknown`."
  (set (vals by-tag)))

(def unmapped
  "Declaration tags elm-syntax can emit that this policy does not map."
  (into (sorted-set)
        (remove #(not= :elm/unknown (tag->kind %)))
        vocab/declaration-tags))

(def ^:const block-terminated
  "Kinds whose source form has no terminating punctuation at all.

   ALL of them, which is why this is a set of everything rather than a
   distinction: Elm has no statement terminator. Named anyway, so a renderer
   asking the question gets an answer instead of an assumption."
  #{:elm/fn :elm/type-alias :elm/custom-type :elm/port :elm/infix :elm/destructuring})

(defn terminator
  "The punctuation a declaration of `kind` ends with. Always the empty string
   in Elm."
  [_kind]
  "")
