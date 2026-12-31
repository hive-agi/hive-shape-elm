;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.evidence
  "The tier's `:evidence` entry: what a declaration's TYPES and BODY are.

   `contract` answers the type annotation as ONE malli function schema,
   `lower` answers the equation body in the kernel surface. The tier states
   facts; `hive-shape.lang.evidence` judges provability and lifts.

   Elm's notation is DETACHED, the signature written on its own line above
   the equation, and elm-syntax reattaches the two on one `function`
   declaration node. The tier's own Decl VALUE does not carry that node: it
   carries `:src`, which spans the signature because the declaration's range
   starts there. So both entries reach the AST again, re-parsing `:src` under
   a synthetic module header through the tier's existing port and default
   host. A caller holding the tree already passes it as `opts :node` and
   nothing is re-parsed."
  (:require [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.evidence :as calc]
            [hive-shape-elm.port :as port]))

(def ^:private module-header
  "A declaration is not a compilation unit; elm-syntax parses modules."
  "module Evidence exposing (..)\n\n\n")

(defn- decl-node
  "The elm-syntax declaration node for `decl`, or nil.

   `opts` may carry `:node`, already parsed, and `:host`, an IAstSource to
   substitute for the default."
  [decl opts]
  (or (:node opts)
      (when-let [src (:src decl)]
        (let [host (or (:host opts) elmast/host)
              tree (port/ast-of host (str module-header src "\n"))]
          (when-not (:error tree)
            (first (:declarations tree)))))))

(defn contract
  "`decl`'s type annotation as ONE malli function schema, or nil.

   nil when the declaration is not a function or states no annotation, which
   Elm permits. `:unmapped` names every Elm spelling that became `:any`."
  ([decl] (contract decl nil))
  ([decl opts]
   (when (= "function" (:tag decl))
     (if-let [node (decl-node decl opts)]
       (calc/contract-of node)
       {:error :no-ast}))))

(defn lower
  "`decl`'s equation body in the kernel surface, or `{:error ...}`."
  ([decl] (lower decl nil))
  ([decl opts]
   (if-let [node (decl-node decl opts)]
     (calc/lowering-of node)
     {:error :no-ast})))
