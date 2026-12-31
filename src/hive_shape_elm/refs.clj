;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.refs
  "Every site of one indexed declaration, as hive-shape's RefsAnswer: values,
   ports, types, constructors and operators, resolved by the same
   `calc.graph` the index's edges come from.

   Sites are `[col, end-col)` on a 1-based line and cover the NAME token
   alone, never its qualifier. One is `:def`. The signature's name, the
   declaring module's `exposing` entry and `@docs` line and every importer's
   `exposing` entry are `:use` sites, because a rename that missed them would
   not compile.

   Every site states its `:confidence` (`calc.graph` holds the grades). A
   name two imports supply does not compile; it is answered at 0.5 so that a
   rename holds on it instead of missing it.

   Refusals:
     :refs/unreadable-id       not an id this tier mints
     :refs/not-found           no declaration with that id under root
     :refs/not-a-declaration   a module; its name is a file path too
     :refs/unparsed            a file that does not parse holds the name"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.graph :as graph]
            [hive-shape-elm.calc.ids :as ids]
            [hive-shape-elm.calc.occurrences :as occurrences]
            [hive-shape-elm.collect :as collect]))

(defn- unread-mention
  "The first unparsed file whose text holds `nm`, or nil."
  [root unparsed nm]
  (first (filter #(occurrences/mentions? (slurp (io/file root (:rel %))) nm) unparsed)))

(defn- answer
  [root id {:keys [files unparsed errors]}]
  (let [[rel key] (get-in (graph/id-table files) [:of-id id])
        nm (some-> key occurrences/short-name)
        blind (when nm (unread-mention root unparsed nm))]
    (cond
      (nil? key)
      {:error :refs/not-found
       :reason (str "no declaration " id " under " root
                    (when (seq unparsed)
                      (str "; not parsed: " (str/join ", " (map :rel unparsed)))))}

      (= graph/module-key key)
      {:error :refs/not-a-declaration
       :reason (str id " is a module. Its name is its file's path as well, so it has no"
                    " sites a rename could splice; `:imports` edges answer who imports it")}

      blind
      {:error :refs/unparsed
       :reason (str (:rel blind) " does not parse and mentions `" nm "`: " (:reason blind)
                    "; an answer without it could miss sites")}

      :else
      {:root (str root)
       :id id
       :name nm
       :sites (occurrences/occurrences files rel key)
       :errors (vec errors)})))

(defn refs
  "Every site of `id` under `root`, addressed by the id `index-module` minted."
  [root id opts]
  (if-not (:name (ids/parse id))
    {:error :refs/unreadable-id
     :reason (str "not an id this tier mints: " (pr-str id))}
    (answer root (str id) (collect/linked (or (:host opts) elmast/host) root))))

(defn def-site
  "The one `:def` site among an answer's sites, or nil."
  [answer]
  (first (filter (comp #{:def} :kind) (:sites answer))))

(defn describe-limit
  "One line naming what this answer is and is not, for a report."
  [answer]
  (str (count (:sites answer)) " resolved site(s) for " (:name answer)
       "; value declarations only, resolved through qualifiers, aliases,"
       " exposing lists and local binders"))
