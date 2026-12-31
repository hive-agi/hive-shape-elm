;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.port
  "The tier's ports. Protocols only, no requires, so load order cannot break.

   TWO, not three. `elm-format` takes no config file and its only flag is
   `--elm-version`, so there is no `IProjectFacts` to segregate: measured, the
   same bytes format identically from any directory. That is the Zig shape,
   not the Rust one.")

(defprotocol IAstSource
  "Elm SOURCE TEXT -> the elm-syntax tree as data. Text, not a path."
  (available? [host]
    "True iff this host can answer right now. Never throws.")
  (ast-of [host source]
    "Elm source -> the tree as data, or a map carrying `:error`.
     A parse failure is a value, not an exception."))

(defprotocol IAstBatch
  "OPTIONAL beside `IAstSource`: many files in one go. A host without it is
   asked file by file."
  (asts-of [host paths f]
    "`(f path tree-or-error)` for every path, in order; answers a vector of
     the results. `f` runs as each tree arrives, so the trees of a large
     root are never held together."))

(defprotocol IFormatter
  "The formatter, as an ORACLE. Cleanliness is DERIVED from `format-source`,
   never asked separately, so the two cannot disagree."
  (formatter-available? [fmt]
    "True iff the formatter can run right now. Never throws.")
  (format-source [fmt source]
    "Elm source -> `{:source formatted}`, or `{:error ...}`. No facts
     argument: the oracle is a function of the source alone."))
