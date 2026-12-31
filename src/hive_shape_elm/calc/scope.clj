;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.scope
  "Elm's own name resolution, over data. Pure.

   A DECLARATION KEY is the name half of an id: `size`, `Store`, `|=`, and
   `Msg.Inc` for a constructor of `Msg`. A record alias `R` has one key, `R`,
   which is both the type and the function that builds the record.

   An INTERFACE is what one module lets others name:

     {:values {name target} :types {name target} :ops {name target}
      :constructors {type-name [name ...]}}

   A target is any map; two names are the same declaration when their targets
   are equal. `interface` reads one off a parsed file, `docs-interface` off a
   package's docs.json, which the compiler wrote.

   The rules, each checked against `elm make` 0.19.3:
     - a local binding wins, then the module's own declaration, then imports
     - a qualifier is the alias when one is given, and then the module's own
       name no longer works; several imports may share one alias
     - a name two imports supply is an error wherever it is used, so it is
       answered `:ambiguous`, never picked
     - the default imports stay in force beside an explicit import of the
       same module"
  (:require [clojure.string :as str]
            [hive-shape-elm.calc.ast :as ast]))

(def spaces "Interface key per site `:space`." {:value :values :type :types :op :ops})

;; =============================================================================
;; Exposing lists
;; =============================================================================

(defn exposing-entries
  "An exposingList Node -> `:all`, nil for none, or
   `[{:space :name :open? :range}]`. `:range` covers the name alone."
  [node]
  (when node
    (let [v (ast/node-value node)]
      (if (= "all" (ast/variant v))
        :all
        (mapv (fn [e]
                (let [ev (ast/node-value e)
                      t (ast/variant ev)
                      p (ast/payload ev)
                      nm (:name p)
                      [sl sc] (ast/node-range e)
                      sc (if (= "infix" t) (inc sc) sc)]
                  {:space (case t "function" :value "infix" :op :type)
                   :name nm
                   :open? (boolean (:open p))
                   :range [sl sc sl (+ sc (count nm))]}))
              (ast/payload v))))))

(defn module-exposing
  "What the file's own header exposes, as `exposing-entries`."
  [tree]
  (some-> tree :moduleDefinition ast/node-value ast/payload :exposingList exposing-entries))

(defn import-entries
  "Every import of a file: `{:module :alias :exposing :range :name-range}`."
  [tree]
  (mapv (fn [i]
          (let [v (ast/node-value i)]
            {:module (str/join "." (-> v :moduleName ast/node-value))
             :name-range (-> v :moduleName ast/node-range)
             :alias (some->> v :moduleAlias ast/node-value (str/join "."))
             :exposing (exposing-entries (:exposingList v))
             :range (ast/node-range i)}))
        (:imports tree)))

(def default-imports
  "What every module outside elm/core imports without writing it."
  (letfn [(exposing [t open?] [{:space :type :name t :open? open?}])]
    [{:module "Basics" :exposing :all}
     {:module "List" :exposing [{:space :op :name "::"}]}
     {:module "Maybe" :exposing (exposing "Maybe" true)}
     {:module "Result" :exposing (exposing "Result" true)}
     {:module "String" :exposing (exposing "String" false)}
     {:module "Char" :exposing (exposing "Char" false)}
     {:module "Tuple"}
     {:module "Debug"}
     {:module "Platform" :exposing (exposing "Program" false)}
     {:module "Platform.Cmd" :alias "Cmd" :exposing (exposing "Cmd" false)}
     {:module "Platform.Sub" :alias "Sub" :exposing (exposing "Sub" false)}]))

(def list-type
  "The type `List` is the compiler's own: elm/core does not declare it, it is
   in scope bare in every module, and `List.List` is a naming error."
  {:external "elm/core" :module "List" :key "List"})

;; =============================================================================
;; Declarations and interfaces
;; =============================================================================

(defn- decl-row [space nm key range extra]
  (merge {:space space :name nm :key key :range range} extra))

(defn declared
  "Every name a file declares at top level, constructors included:
   `[{:space :name :key :range :container? :record?}]`."
  [tree]
  (into []
        (mapcat
         (fn [d]
           (let [v (ast/node-value d) p (ast/payload v)
                 {nm :value r :range} (ast/decl-name-node v)]
             (case (ast/variant v)
               ("function" "port") [(decl-row :value nm nm r nil)]
               "infix" (let [[sl sc] r] [(decl-row :op nm nm [sl (inc sc) sl (+ 1 sc (count nm))] nil)])
               "typeAlias" [(decl-row :type nm nm r
                                      (when (= "record" (-> p :typeAnnotation ast/node-value ast/variant))
                                        {:record? true}))]
               "typedecl" (cons (decl-row :type nm nm r nil)
                                (map (fn [c]
                                       (let [{cn :value cr :range} (:name (ast/node-value c))]
                                         (decl-row :value cn (str nm "." cn) cr {:container nm})))
                                     (:constructors p)))
               nil))))
        (:declarations tree)))

(def empty-interface {:values {} :types {} :ops {} :constructors {}})

(defn- add-value [i nm target] (assoc-in i [:values nm] target))

(defn- add-constructor [i tname cname target]
  (-> (add-value i cname target) (update-in [:constructors tname] (fnil conj []) cname)))

(defn own-names
  "Everything `rows` (as `declared` answers) puts in scope inside the module.
   `target-of` turns a declaration key into a target."
  [rows target-of]
  (reduce (fn [i {:keys [space name key container record?]}]
            (let [t (target-of key)]
              (cond
                container (add-constructor i container name t)
                record? (-> i (assoc-in [:types name] t) (add-constructor name name t))
                :else (assoc-in i [(spaces space) name] t))))
          empty-interface
          rows))

(defn restrict
  "The part of interface `i` an exposing list lets through. nil lets nothing
   through, `:all` everything. A type's constructors come with `T(..)`, and a
   record alias brings its constructor by its bare name."
  [i exposing]
  (cond
    (nil? exposing) empty-interface
    (= :all exposing) i
    :else
    (reduce (fn [acc {:keys [space name open?]}]
              (let [k (spaces space)
                    t (get-in i [k name])
                    cs (get-in i [:constructors name])
                    brought (when (and t (= :type space))
                              (if open? cs (filter #(= t (get-in i [:values %])) cs)))]
                (reduce (fn [a c] (add-constructor a name c (get-in i [:values c])))
                        (cond-> acc t (assoc-in [k name] t))
                        brought)))
            empty-interface
            exposing)))

(defn docs-interface
  "One module of a package's docs.json as an interface. docs.json lists only
   what the module exposes, and a type's constructors only when it exposes
   them. `target-of` turns a name into a target."
  [{:keys [unions aliases values binops]} target-of]
  (as-> empty-interface i
    (reduce (fn [i {nm :name cases :cases}]
              (reduce (fn [i [c]] (add-constructor i nm c (target-of (str nm "." c))))
                      (assoc-in i [:types nm] (target-of nm))
                      cases))
            i unions)
    (reduce (fn [i {nm :name t :type}]
              (cond-> (assoc-in i [:types nm] (target-of nm))
                (and (str/starts-with? (str t) "{") (not (re-find #"^\{ *[a-z]\w* +\|" (str t))))
                (add-constructor nm nm (target-of nm))))
            i aliases)
    (reduce (fn [i {nm :name}] (add-value i nm (target-of nm))) i values)
    (reduce (fn [i {nm :name}] (assoc-in i [:ops nm] (target-of nm))) i binops)))

;; =============================================================================
;; A file's scope, and looking a name up in it
;; =============================================================================

(defn file-scope
  "What a file can name. `own` is its `own-names`; `imports` its import
   entries, defaults included; `interface-of` answers a module's interface,
   or nil when it could not be read.

     {:own i :bare i-of-sets :qualified {qualifier i-of-sets}
      :unread {:bare #{module} :qualified {qualifier #{module}}}}

   An i-of-sets holds, per name, the SET of targets the imports supply."
  [own imports interface-of]
  (letfn [(gather [acc path i]
            (reduce (fn [acc [k names]]
                      (reduce (fn [acc [nm t]] (update-in acc (conj path k nm) (fnil conj #{}) t))
                              acc names))
                    acc
                    (select-keys i [:values :types :ops])))]
    (reduce (fn [acc {:keys [module alias exposing]}]
              (let [q (or alias module)]
                (if-let [i (interface-of module)]
                  (-> acc
                      (gather [:qualified q] i)
                      (gather [:bare] (restrict i exposing)))
                  (-> acc
                      (update-in [:unread :qualified q] (fnil conj #{}) module)
                      (cond-> (= :all exposing) (update-in [:unread :bare] (fnil conj #{}) module)
                              (sequential? exposing)
                              (update-in [:unread :named] (fnil into {})
                                         (map (fn [{:keys [space name]}] [[space name] module]))
                                         exposing))))))
            {:own own :bare {:types {"List" #{list-type}}} :qualified {}
             :unread {:bare #{} :qualified {} :named {}}}
            imports)))

(defn lookup
  "Where a site's name leads:

     {:target t}                       and `:unread #{module}` when an
                                       `exposing (..)` beside it was not read
     {:local? true}                    a parameter, a let or a pattern
     {:unresolved :no-name}            a call whose callee is no name
     {:unresolved :ambiguous :targets} two imports supply it
     {:unresolved :unread-module :modules}  it can only come from a module
                                       that could not be read
     {:unresolved :not-found}          nothing in scope has that name"
  [scope {:keys [space name qualifier local?]}]
  (let [k (spaces space)
        bare? (= "" qualifier)
        own (when bare? (get-in scope [:own k name]))]
    (cond
      local? {:local? true}
      (= :none space) {:unresolved :no-name}
      own {:target own}
      :else
      (let [ts (get-in scope (if bare? [:bare k name] [:qualified qualifier k name]))
            unread (if bare?
                     (get-in scope [:unread :bare])
                     (get-in scope [:unread :qualified qualifier]))
            named (when bare? (get-in scope [:unread :named [space name]]))]
        (cond
          (= 1 (count ts)) (cond-> {:target (first ts)} (seq unread) (assoc :unread unread))
          (seq ts) {:unresolved :ambiguous :targets ts}
          named {:unresolved :unread-module :modules #{named}}
          (seq unread) {:unresolved :unread-module :modules unread}
          :else {:unresolved :not-found})))))
