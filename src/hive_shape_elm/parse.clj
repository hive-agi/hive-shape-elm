;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.parse
  "Elm source text -> node. The inverse of `hive-shape-elm.render`.

   Answers where node can run the committed helper. A runtime condition, not a
   capability claim: the descriptor names this entry unconditionally and
   `available?` is the probe."
  (:require [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.ids :as ids]
            [hive-shape-elm.calc.constructor :as constructor]
            [hive-shape-elm.calc.scope :as scope]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.policy.kind :as kind]
            [hive-shape-elm.port :as port]
            [hive-shape-elm.calc.form :as form]))

(defn available?
  "True iff an Elm AST can be read right now. Never throws."
  ([] (available? elmast/host))
  ([host] (port/available? host)))

(defn promote-decl
  "One elm-syntax declaration -> a node.

   `:src` is the declaration's exact bytes, so the node renders back to what
   it came from whether or not its kind is modelled structurally.

   `node`, the declaration's elm-syntax Node, is optional. With it, the parts
   `calc.form` cuts are attached and `:structured? true` is set only when
   rendering those parts reproduces `:src` byte for byte; otherwise the node
   carries no parts and `:structured? false`."
  ([source module d] (promote-decl source module d nil))
  ([source module d node]
   (let [src (lines/slice source (:line d) (:end-line d))
         k (kind/tag->kind (:tag d))
         parts (when node
                 (form/parts-of (vec (lines/split-lines* source)) node))
         candidate (when parts (merge {:kind k} parts))
         structured? (boolean (and candidate (= src (form/render-parts candidate))))]
     (cond-> {:id (ids/mint module (:name d))
              :kind k
              :tag (str (:tag d))
              :name (str (:name d))
              :module (str module)
              :src src
              :line (:line d)
              :end-line (:end-line d)
              :exported (boolean (:exported d))
              :test false
              :structured? structured?}
       structured? (merge (dissoc parts :name))
       structured? (assoc :stated (filterv parts [:documentation :signature]))
       (:name-line d) (assoc :name-line (:name-line d)
                             :name-col (:name-col d)
                             :name-end-col (:name-end-col d))))))

(def fragment-header
  "The header a header-less fragment is parsed under. `port module` admits a
   `port` declaration; the import keeps a leading doc comment attached to the
   fragment's first declaration instead of the module."
  "port module Fragment exposing (..)\n\nimport Basics\n")

(def ^:private fragment-header-lines
  (dec (lines/line-count fragment-header)))

(defn- module-header?
  "True when `source` opens with a module header, after comments and blanks."
  [source]
  (boolean
   (re-find #"\A(?:\s|--[^\n]*\n|\{-(?s:.*?)-\})*(?:port\s+|effect\s+)?module\s"
            (str source))))

(defn tree-of
  "Elm source -> `{:tree t :fragment? bool}`, or a map carrying `:error`.

   Source without a module header is parsed under `fragment-header`, and
   its tree is reduced to the fragment: ranges relative to the fragment's
   first line, no module definition, no imports. A source with a header is
   parsed as it is."
  [host source]
  (let [a (port/ast-of host source)]
    (cond
      (not (:error a)) {:tree a :fragment? false}
      (module-header? source) a
      :else
      (let [f (port/ast-of host (str fragment-header source))]
        (if (:error f)
          a
          {:tree (ast/fragment-tree f fragment-header-lines) :fragment? true})))))

(defn- constructor-decls
  "The constructors of `tree` as declarations of `:kind :elm/constructor`,
   each with its type as `:container`. One named like a top-level declaration
   (`type Id = Id Int`) is named `Id.Id`, so that `Id` alone stays the type."
  [source module tree decls]
  (let [taken (into #{} (map :name) decls)
        open (into #{} (comp (filter :open?) (map :name))
                   (let [e (scope/module-exposing tree)] (when (sequential? e) e)))
        all? (= :all (scope/module-exposing tree))]
    (for [{:keys [container name line end-line name-range]} (constructor/constructors tree)
          :let [[nl nc _ nec] name-range]]
      {:id (ids/mint module (str container "." name))
       :kind :elm/constructor
       :tag "constructor"
       :name (if (taken name) (str container "." name) name)
       :container container
       :module (str module)
       :src (lines/slice source line end-line)
       :line line :end-line end-line
       :exported (boolean (or all? (open container)))
       :test false
       :name-line nl :name-col nc :name-end-col nec})))

(defn- parse-constructor
  "A constructor's own lines, `    | Moved Int`, as a fragment holding it; nil
   when `source` does not open that way or does not parse."
  [host source]
  (when-let [as-type (constructor/fragment source)]
    (let [r (tree-of host as-type)
          up (fn [d k] (update d k dec))]
      (when-not (:error r)
        {:kind :elm/file :src source :module "" :imports [] :fragment? true
         :tree (:tree r)
         :decls (mapv #(-> (dissoc % :container) (up :line) (up :end-line) (up :name-line)
                           (assoc :src (lines/slice source (dec (:line %)) (dec (:end-line %)))))
                      (constructor-decls as-type "" (:tree r) []))}))))

(defn- by-position
  "Declarations in source order, each type followed by its constructors."
  [decls]
  (vec (sort-by (juxt :line (comp some? :container)) decls)))

(defn parse
  "Elm source -> the file node, or a map carrying `:error`.

   `:decls` holds the top-level declarations and, after each custom type, its
   constructors, told apart by `:container`.

   A whole module, or a header-less fragment of top-level declarations; a
   fragment answers `:fragment? true`, module \"\", and lines relative to
   its own first line.

   A parse failure is a VALUE: bad input is the normal case for a parser."
  ([source] (parse source nil))
  ([source opts]
   (let [host (or (:host opts) elmast/host)
         r (tree-of host source)]
     (if (:error r)
       (or (parse-constructor host source) r)
       (let [a (:tree r)
             module (or (ast/module-name a) "")
             top (mapv #(promote-decl source module %1 %2)
                       (ast/declarations a) (:declarations a))]
         (cond-> {:kind :elm/file
                  :src source
                  :module module
                  :imports (ast/imports a)
                  :tree a
                  :decls (ids/uniquify
                          (by-position (into top (constructor-decls source module a top))))}
           (:fragment? r) (assoc :fragment? true)))))))

(defn parse-module
  "Probe or read a module root. With `{:probe? true}` answers
   `{:available? bool}` without parsing anything."
  [_root opts]
  (let [host (or (:host opts) elmast/host)]
    (if (:probe? opts)
      {:available? (available? host)}
      {:error :parse/use-index
       :reason "a whole module is indexed by hive-shape-elm.index/index-module"})))
