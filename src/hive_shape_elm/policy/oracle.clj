;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.policy.oracle
  "The render law, asked of an oracle. A POLICY over one port.

   `(fmt (fmt s)) = (fmt s)` is what licenses rendering without shelling out.
   Unlike the Rust tier there is no config to be relative to, so an answer
   here needs no provenance.

   Depends on `port`, never on `boundary`."
  (:require [hive-shape-elm.port :as port]))

(defn formatted
  "`source` -> the oracle's answer, `{:source ...}` or `{:error ...}`."
  [fmt source]
  (port/format-source fmt source))

(defn clean?
  "Is `source` already what the oracle would produce?

   `{:ok bool :expected text}`, or the oracle's `{:error ...}`. Cleanliness is
   DERIVED from the formatted text, never asked separately, so the two cannot
   disagree."
  [fmt source]
  (let [a (formatted fmt source)]
    (if (:error a)
      a
      {:ok (= (:source a) source) :expected (:source a)})))

(defn law-holds?
  "Does `(fmt (fmt s)) = (fmt s)` hold for `source`?

   The law itself, not a claim about one file: a tier whose oracle fails it
   cannot render without shelling out at all."
  [fmt source]
  (let [once (formatted fmt source)]
    (if (:error once)
      once
      (let [twice (formatted fmt (:source once))]
        (if (:error twice)
          twice
          {:ok (= (:source once) (:source twice))})))))
