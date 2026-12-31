;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.resolve
  "The names ONE file uses, before any other file is read. Pure.

   What a name leads to is `calc.graph`'s question; an import edit only needs
   to know which names the file writes."
  (:require [hive-shape-elm.calc.sites :as sites]))

(defn referenced-qualified
  "Every `[qualifier name]` the file names, values, types, constructors and
   operators alike. A bare name has qualifier \"\"; a local one is left out."
  [file]
  (into #{}
        (comp (mapcat sites/decl-sites)
              (remove #(or (:local? %) (= :none (:space %))))
              (map (juxt :qualifier :name)))
        (:declarations file)))
