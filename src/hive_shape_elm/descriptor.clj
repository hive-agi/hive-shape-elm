;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.descriptor
  "What hive-shape-elm can do for Elm, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Entry points are SYMBOLS, not vars: a var would load the
   namespace it points at."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  "hive-shape-elm's tier, as data.

   `:comment` carries `:block` because Elm has one, `{- -}`, and it nests.

   `:formatter` names elm-format as an ORACLE. Measured: it takes no config
   file and its output does not depend on the directory it runs in, so unlike
   rustfmt it IS a function of the source alone, and `:verify` needs no
   provenance in its answer.

   `:extent` is read from the elm-syntax AST rather than by counting
   delimiters, so it is exact rather than exact-over-formatted-source. Elm is
   indentation-significant and has no statement terminator; there is nothing
   to count.

   `:index` reports imports, calls, usage and tests, each edge joined by a
   complete name resolution and stating its confidence.

   `:refs` answers from the same resolution, read off the AST, so a name in a
   string or a comment is never a site; the module's `@docs` lines are.

   `:evidence` states a declaration's type annotation as one malli function
   schema and its equation body in the kernel surface. Elm writes the
   signature DETACHED, on its own line, and elm-syntax reattaches the two on
   one declaration node, so both entries read the same node."
  {:language   :elm
   :extensions #{"elm"}
   :comment    {:line "--" :block ["{-" "-}"]}
   :render     {:file 'hive-shape-elm.render/render-file
                :node 'hive-shape-elm.render/render}
   :extent     'hive-shape-elm.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-elm.edit/replace-decl
                :replace-decl-with 'hive-shape-elm.edit/replace-decl-with
                :insert-decl-after 'hive-shape-elm.edit/insert-decl-after
                :delete-decl       'hive-shape-elm.edit/delete-decl}
   :verify     'hive-shape-elm.edit/verify
   :validate   'hive-shape-elm.schema/node?
   :formatter  {:command "elm-format" :role :oracle}
   :parse      'hive-shape-elm.parse/parse
   :index      'hive-shape-elm.index/index-module
   :refs       'hive-shape-elm.refs/refs
   :check      'hive-shape-elm.edit/check-module
   :pattern    'hive-shape-elm.rewrite/pattern
   :imports    'hive-shape-elm.imports/edit-imports
   :evidence   {:contract 'hive-shape-elm.evidence/contract
                :lower    'hive-shape-elm.evidence/lower}})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier. The schema is hive-shape's,
   so a tier cannot drift from the registry that admits it."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure."
  [d]
  (ls/entry-symbols d))
