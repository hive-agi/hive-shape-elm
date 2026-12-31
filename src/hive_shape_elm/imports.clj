;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.imports
  "The file's MODULE SURFACE: its `import` declarations and its own
   `exposing` list, edited through hive-shape's ImportOps.

   An ImportPath is one of:

     \"Dict\"                          an import of a module
     \"Dict as D\"                     with an alias
     \"Dict exposing (Dict, empty)\"   with names; merged into an existing
                                     import of the same module
     \"exposing name\"                 an entry of THIS module's exposing
     \"exposing Type(..)\"             list (`exposing` is a keyword in Elm,
                                     so it can never be a module name)

   `:remove` runs before `:add`. A missing removal and a duplicate addition
   are no-ops, never errors.

   Located by the elm-syntax AST, never by line regex: an import or an
   exposing list may span several lines. The edited region is re-rendered
   one entry per line and the whole file normalised by the formatter oracle;
   the result is then re-parsed and checked to hold exactly the requested
   surface, so a formatter cannot change the meaning unnoticed.

   Refused by name:
     :imports/not-import-ops        not an ImportOps
     :imports/unreadable-path       an ImportPath this tier cannot read
     :imports/unparsed              the source does not parse
     :imports/still-referenced      removing a module the file still names
                                    qualified (`Dict.empty`)
     :imports/exposing-all          editing an `exposing (..)` module list
     :imports/not-declared          exposing a name the module does not declare
     :imports/would-expose-nothing  removing the last exposed name
     :imports/surface-mismatch      the normalised result is not the request"
  (:require [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.port :as port]
            [hive-shape-elm.resolve :as resolve]
            [hive-shape.lang.schema :as ls]))

(def ^:dynamic *ast-source* elmast/host)
(def ^:dynamic *formatter* elmformat/oracle)

;; =============================================================================
;; Reading paths
;; =============================================================================

(def ^:private module-re "[A-Z][A-Za-z0-9_]*(?:\\.[A-Z][A-Za-z0-9_]*)*")
(def ^:private expose-re "(?:[a-z][A-Za-z0-9_]*|[A-Z][A-Za-z0-9_]*(?:\\(\\.\\.\\))?|\\([^()\\s]+\\))")

(defn- split-names [s]
  (->> (str/split (str s) #",") (map str/trim) (remove str/blank?) vec))

(defn read-path
  "One ImportPath -> `{:target :exposing :name n}` or
   `{:target :import :module m :alias a :exposing [n ...] | :all}`, or a
   Failure."
  [path]
  (let [p (str/trim (str path))]
    (if-let [[_ nm] (re-matches (re-pattern (str "exposing\\s+(" expose-re ")")) p)]
      {:target :exposing :name nm}
      (if-let [[_ m a ex] (re-matches (re-pattern (str "(" module-re ")"
                                                       "(?:\\s+as\\s+([A-Z][A-Za-z0-9_]*))?"
                                                       "(?:\\s+exposing\\s*\\((.*)\\))?"))
                                      p)]
        (let [names (when ex (split-names ex))]
          (if (and names (not (every? #(or (= ".." %) (re-matches (re-pattern expose-re) %)) names)))
            {:error :imports/unreadable-path :reason (str "cannot read exposing list of " (pr-str path))}
            (cond-> {:target :import :module m}
              a (assoc :alias a)
              names (assoc :exposing (if (= [".."] names) :all names)))))
        {:error :imports/unreadable-path
         :reason (str (pr-str path) " is neither `Module [as A] [exposing (..)]` nor `exposing <name>`")}))))

;; =============================================================================
;; Reading the tree
;; =============================================================================

(defn- payload [v] (when-let [t (:type v)] (get v (keyword t))))

(defn- expose-entry-text
  "One exposing-list entry Node -> its source spelling."
  [n]
  (let [v (:value n) p (payload v)]
    (case (:type v)
      "infix" (str "(" (:name p) ")")
      "typeexpose" (str (:name p) (when (:open p) "(..)"))
      (:name p))))

(defn- exposing-of
  "An exposingList Node -> `:all`, a vector of spellings, or nil."
  [node]
  (when node
    (let [v (:value node)]
      (if (= "all" (:type v)) :all (mapv expose-entry-text (payload v))))))

(defn- import-entry [i]
  (let [v (:value i)]
    {:module (str/join "." (some-> v :moduleName :value))
     :alias (some->> v :moduleAlias :value (str/join "."))
     :exposing (exposing-of (:exposingList v))
     :range (:range i)}))

(defn- header-of [tree]
  (let [md (:moduleDefinition tree)
        v (:value md)
        p (payload v)]
    {:kind (:type v)
     :range (:range md)
     :exposing (exposing-of (:exposingList p))
     :exposing-range (some-> p :exposingList :range)}))

(defn- declared-names
  "Names `tree` declares at top level, as exposing spellings may name them."
  [tree]
  (into #{} (keep (fn [d] (not-empty (:name d)))) (ast/declarations tree)))

(defn- expose-base [spelling]
  (-> spelling (str/replace #"\(\.\.\)$" "") (str/replace #"^\((.*)\)$" "$1")))

;; =============================================================================
;; Rendering
;; =============================================================================

(defn- render-exposing [xs]
  (if (= :all xs) "(..)" (str "(" (str/join ", " xs) ")")))

(defn- render-import [{:keys [module alias exposing]}]
  (str "import " module
       (when alias (str " as " alias))
       (when (some? exposing) (str " exposing " (render-exposing exposing)))))

(defn- merge-exposing [old new]
  (cond
    (or (= :all old) (= :all new)) :all
    (nil? old) new
    (nil? new) old
    :else (vec (distinct (concat old new)))))

(defn- line-offsets [source]
  (let [ls (str/split source #"\n" -1)]
    (vec (reductions + 0 (map #(inc (count %)) ls)))))

(defn- offset [offs [line col]]
  (+ (nth offs (dec line)) (dec col)))

(defn- splice-range
  "Replace `[sl sc el ec)` of `source` with `text`."
  [source offs [sl sc el ec] text]
  (str (subs source 0 (offset offs [sl sc])) text (subs source (offset offs [el ec]))))

;; =============================================================================
;; The edit
;; =============================================================================

(defn- merge-exposing-one
  "Keep the wider of two spellings of one name: `T(..)` over `T`."
  [old new]
  (if (str/ends-with? new "(..)") new old))

(defn- bare-uses
  "The names `exposing` lists that the file uses unqualified and does not
   declare itself. `:all` answers every unqualified foreign name: the tier
   cannot tell which of them that import supplies."
  [exposing refs declared]
  (let [bare (into #{} (comp (filter #(= "" (first %))) (map second) (remove declared)) refs)]
    (cond
      (nil? exposing) #{}
      (= :all exposing) bare
      :else (into #{} (filter (set (map expose-base exposing))) bare))))

(defn- apply-ops
  "Plan the new surface from `tree`. -> `{:imports [...] :exposing ...}` or a Failure."
  [tree removes adds]
  (let [header (header-of tree)
        imports (mapv import-entry (:imports tree))
        refs (resolve/referenced-qualified tree)
        declared (declared-names tree)
        qualifiers (into #{} (map first) refs)
        step (fn [acc {:keys [op path]}]
               (let [r (read-path path)]
                 (if (:error r)
                   (reduced r)
                   (case [op (:target r)]
                     [:remove :import]
                     (let [hit (first (filter #(= (:module r) (:module %)) (:imports acc)))
                           written (when hit (or (:alias hit) (:module hit)))]
                       (cond
                         (nil? hit) acc

                         (some? (:exposing r))
                         (let [gone (set (map expose-base (if (= :all (:exposing r)) [] (:exposing r))))
                               used (into #{} (filter gone) (bare-uses (:exposing hit) refs declared))]
                           (if (seq used)
                             (reduced {:error :imports/still-referenced
                                       :reason (str "the file still uses " (str/join ", " (sort used))
                                                    " unqualified; un-exposing it would not compile")})
                             (update acc :imports
                                     (fn [is] (mapv #(if (= (:module r) (:module %))
                                                       (update % :exposing
                                                               (fn [ex] (if (or (= :all ex) (nil? ex)) ex
                                                                            (not-empty (vec (remove (comp gone expose-base) ex))))))
                                                       %) is)))))

                         (contains? qualifiers written)
                         (reduced {:error :imports/still-referenced
                                   :reason (str "the file still names " written ".<x>; removing `import "
                                                (:module r) "` would not compile")})

                         (seq (bare-uses (:exposing hit) refs declared))
                         (reduced {:error :imports/still-referenced
                                   :reason (str "the file still uses "
                                                (str/join ", " (sort (bare-uses (:exposing hit) refs declared)))
                                                " unqualified, which `import " (:module r)
                                                "` may supply; removing it would not compile")})

                         :else
                         (update acc :imports (fn [is] (filterv #(not= (:module r) (:module %)) is)))))

                     [:add :import]
                     (if-let [hit (first (filter #(= (:module r) (:module %)) (:imports acc)))]
                       (if (and (:alias r) (:alias hit) (not= (:alias r) (:alias hit)))
                         (reduced {:error :imports/alias-conflict
                                   :reason (str (:module r) " is already imported as " (:alias hit))})
                         (update acc :imports
                                 (fn [is] (mapv #(if (= (:module r) (:module %))
                                                   (cond-> (update % :exposing merge-exposing (:exposing r))
                                                     (:alias r) (assoc :alias (:alias r)))
                                                   %) is))))
                       (update acc :imports conj {:module (:module r) :alias (:alias r)
                                                  :exposing (:exposing r)}))

                     [:remove :exposing]
                     (let [ex (:exposing acc)]
                       (cond
                         (= :all ex) (reduced {:error :imports/exposing-all
                                               :reason "the module exposes (..); removing one name needs an explicit list"})
                         (not-any? #(= (expose-base (:name r)) (expose-base %)) ex) acc
                         (= 1 (count ex)) (reduced {:error :imports/would-expose-nothing
                                                    :reason "an Elm module must expose at least one name"})
                         :else (assoc acc :exposing (filterv #(not= (expose-base (:name r)) (expose-base %)) ex))))

                     [:add :exposing]
                     (let [ex (:exposing acc) b (expose-base (:name r))]
                       (cond
                         (= :all ex) acc
                         (not (contains? declared b))
                         (reduced {:error :imports/not-declared
                                   :reason (str "the module declares no `" b "`, so it cannot expose it")})
                         (some #(= b (expose-base %)) ex)
                         (assoc acc :exposing (mapv #(if (= b (expose-base %)) (merge-exposing-one % (:name r)) %) ex))
                         :else (assoc acc :exposing (conj ex (:name r)))))))))]
    (reduce step {:imports imports :exposing (:exposing header)}
            (concat (map (fn [p] {:op :remove :path p}) removes)
                    (map (fn [p] {:op :add :path p}) adds)))))

(defn- norm-import
  "An import entry as a comparable value: alias nil when absent, exposing a set."
  [{:keys [module alias exposing]}]
  {:module module :alias alias
   :exposing (if (sequential? exposing) (set exposing) exposing)})

(defn- surface [tree]
  {:imports (into #{} (map (comp norm-import import-entry)) (:imports tree))
   :exposing (let [e (:exposing (header-of tree))] (if (= :all e) :all (set e)))})

(defn- planned-surface [{:keys [imports exposing]}]
  {:imports (into #{} (map norm-import) imports)
   :exposing (if (= :all exposing) :all (set exposing))})

(defn- body-text
  "`source` from the first declaration on: what an import edit must not touch."
  [source tree]
  (if-let [[sl] (:range (first (:declarations tree)))]
    (str/join "\n" (drop (dec sl) (str/split source #"\n" -1)))
    ""))

(defn- range-text [source offs [sl sc el ec]]
  (subs source (offset offs [sl sc]) (offset offs [el ec])))

(defn- comment-in-block?
  "True when a comment lies inside the import block; re-rendering it would drop it."
  [tree]
  (when-let [is (seq (:imports tree))]
    (let [first-line (first (:range (first is)))
          last-line (nth (:range (last is)) 2)]
      (some (fn [c] (let [[sl] (:range c)] (<= first-line sl last-line))) (:comments tree)))))

(defn- rewrite-source
  "Splice the planned surface into `source` at the AST's ranges. An import
   the plan leaves unchanged keeps its original text."
  [source tree {:keys [imports exposing]}]
  (let [offs (line-offsets source)
        header (header-of tree)
        old-imports (:imports tree)
        original (into {} (map (fn [i] [(norm-import (import-entry i)) (range-text source offs (:range i))]))
                       old-imports)
        block (str/join "\n" (map #(or (get original (norm-import %)) (render-import %))
                                  (sort-by :module imports)))
        s1 (cond
             (seq old-imports)
             (let [[sl sc] (:range (first old-imports))
                   [_ _ el ec] (:range (last old-imports))]
               (splice-range source offs [sl sc el ec] block))

             (seq imports)
             (let [[_ _ el ec] (:range header)]
               (splice-range source offs [el ec el ec] (str "\n\n" block)))

             :else source)]
    (if (and (:exposing-range header)
             (not= (if (= :all exposing) :all (set exposing))
                   (let [e (:exposing header)] (if (= :all e) :all (set e)))))
      (splice-range s1 offs (:exposing-range header) (str "exposing " (render-exposing exposing)))
      s1)))

(defn edit-imports
  "Apply `ops` (hive-shape's ImportOps) to `source`'s module surface.

   Answers `{:ok source}`, or a Failure named in the namespace doc. `{}` and
   ops that change nothing answer the input unchanged, byte for byte. An
   input elm-format would rewrite is refused (`:input-not-formatted`): the
   normalising pass would otherwise change lines nobody asked to change."
  [source ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    (if (and (empty? (:remove ops)) (empty? (:add ops)))
      {:ok source}
      (let [tree (port/ast-of *ast-source* source)]
        (if (:error tree)
          {:error :imports/unparsed :reason (str "elm-syntax could not parse the file: " (:reason tree))}
          (let [plan (apply-ops tree (:remove ops) (:add ops))]
            (cond
              (:error plan) plan

              (= (planned-surface plan) (surface tree))
              {:ok source}

              (comment-in-block? tree)
              {:error :imports/comment-in-block
               :reason "a comment sits inside the import block; re-rendering the block would drop it"}

              :else
              (let [in (port/format-source *formatter* source)]
                (cond
                  (:error in) in
                  (not= source (:source in))
                  {:error :input-not-formatted
                   :reason "the source was not elm-format-clean BEFORE the edit, so no edit was attempted"}
                  :else
                  (let [raw (rewrite-source source tree plan)
                        fmt (port/format-source *formatter* raw)]
                    (if (:error fmt)
                      fmt
                      (let [out (:source fmt)
                            t2 (port/ast-of *ast-source* out)]
                        (cond
                          (:error t2) {:error :imports/surface-mismatch
                                       :reason "the edited file no longer parses"}
                          (not= (planned-surface plan) (surface t2))
                          {:error :imports/surface-mismatch
                           :reason (str "planned " (pr-str (planned-surface plan))
                                        " but the file now holds " (pr-str (surface t2)))}
                          (not= (body-text source tree) (body-text out t2))
                          {:error :imports/surface-mismatch
                           :reason "the edit changed text below the import block"}
                          :else {:ok out})))))))))))))

(defn imported
  "Every module name `source` imports, in source order, or [] when it does
   not parse."
  [source]
  (let [t (port/ast-of *ast-source* source)]
    (if (:error t) [] (ast/imports t))))
