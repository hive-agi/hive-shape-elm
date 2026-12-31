;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.edit
  "Extents, the four edit operations, the verify postcondition and the module
   gate.

   The ports arrive through vars, so a caller rebinds `*formatter*` or
   `*ast-source*` and the seam resolves at call time. Nothing here names a
   subprocess.

   The extent is read from the AST, not guessed by counting delimiters: Elm is
   indentation-significant and has no statement terminator, so there is
   nothing to count. elm-syntax reports each declaration's exact range, which
   makes this tier's extent EXACT rather than exact-over-formatted-source."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.constructor :as constructor]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.policy.oracle :as oracle]
            [hive-shape-elm.port :as port]
            [hive-shape-elm.render :as render]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.boundary.elmmake :as elmmake]
            [hive-shape-elm.index :as index]))

(def ^:dynamic *formatter*
  "The `IFormatter` edits are held to. Rebind to substitute the oracle."
  elmformat/oracle)

(def ^:dynamic *ast-source*
  "The `IAstSource` extents are read from."
  elmast/host)

;; =============================================================================
;; Verify
;; =============================================================================

(defn formatted?
  "True iff the oracle would leave `source` alone. nil when it could not look."
  [source]
  (let [a (oracle/clean? *formatter* source)]
    (when-not (:error a) (:ok a))))

(defn verify
  "Source -> the source, or a map carrying `:error`.

   The tier's `:verify` entry, and the postcondition every edit re-asserts."
  ([source] (verify source nil))
  ([source _opts]
   (let [a (oracle/clean? *formatter* source)]
     (cond
       (:error a) a
       (:ok a) source
       :else {:error :not-formatted
              :reason "elm-format would reformat this source"
              :formatted (:expected a)}))))

;; =============================================================================
;; Extent
;; =============================================================================

(defn decl-extent
  "The 1-based inclusive line range of the declaration `line` addresses, as
   `{:start-line n :end-line n}`, or a map carrying `:error`.

   A MAP, not a pair: hive-shape's laws read `:start-line` and `:end-line` by
   name and a vector answers them nil, which throws inside the law.

   The range is the whole declaration, doc comment and signature included.
   `line` addresses it from anywhere in its HEAD: its doc comment, its
   signature or its name line. A line inside the body answers
   `:extent/body-line` with `:starts-line`, unless `opts` carries
   `:within? true`, which resolves a body line to its declaration too.

   The line of a constructor addresses that constructor, and the answer then
   carries `:constructor`.

   `source` may be a whole module or a header-less fragment
   (`hive-shape-elm.parse/tree-of`)."
  ([source line] (decl-extent source line nil))
  ([source line opts]
   (let [host (or (:host opts) *ast-source*)
         n (lines/line-count source)]
     (cond
       (or (nil? line) (< line 1) (> line n))
       {:error :extent/out-of-range
        :reason (str "line " line " is outside a source of " n " lines")}

       :else
       (let [r (parse/tree-of host source)]
         (if (:error r)
           r
           (let [{:keys [decl body-of]} (ast/decl-at (ast/declarations (:tree r)) line)
                 member (when-not decl (constructor/at (:tree r) line))
                 hit (or decl member (when (:within? opts) body-of))]
             (cond
               hit (cond-> {:start-line (:line hit) :end-line (:end-line hit)}
                     member (assoc :constructor member))

               body-of
               {:error :extent/body-line
                :reason (str "line " line " is inside the body of `" (:name body-of)
                             "`, which starts on line " (:line body-of))
                :starts-line (:line body-of)}

               :else
               {:error :extent/no-declaration
                :reason (str "no top-level declaration covers line " line)}))))))))

;; =============================================================================
;; Edits
;; =============================================================================

(defn- splice
  [source {:keys [start-line end-line]} text]
  (lines/splice source start-line end-line text))

(defn- edited
  "Apply `f` to produce candidate source, then hold it to the postcondition.

   Answers `{:source text}` rather than the bare text, so a success and a
   refusal are told apart by SHAPE. The input is checked FIRST and separately,
   so a caller learns which side of the edit was unclean."
  [source f]
  (let [in (formatted? source)]
    (cond
      (nil? in) {:error :elm-format/no-toolchain
                 :reason "elm-format is not available, so an edit cannot be verified"}
      (false? in) {:error :input-not-formatted
                   :reason "the source was not elm-format-clean BEFORE the edit, so no edit was attempted"}
      :else
      (let [candidate (f)
            v (verify candidate)]
        (if (:error v) v {:source candidate})))))

(defn- decl-text
  "`new-text` as it is spliced: trailing whitespace removed, so a caller may
   pass a body with or without a final newline; and, when it holds several
   top-level declarations separated only by blank lines, each such gap set
   to `lines/separator-lines`. A gap holding anything else is kept as is.
   nil stays nil."
  [new-text]
  (when (some? new-text)
    (let [t (str/replace new-text #"\s+\z" "")
          r (parse/tree-of *ast-source* t)
          ds (when-not (:error r) (ast/declarations (:tree r)))]
      (if (< (count ds) 2)
        t
        (let [ls (lines/split-lines* t)
              blank-gap? (fn [a b] (every? #(str/blank? (nth ls (dec %))) (range a b)))
              sep (apply str (repeat (inc lines/separator-lines) "\n"))]
          (str
           (lines/slice t 1 (:end-line (first ds)))
           (apply str
                  (map (fn [prev d]
                         (let [a (inc (:end-line prev)) b (:line d)]
                           (str (if (blank-gap? a b)
                                  sep
                                  (str "\n" (lines/slice t a (dec b)) "\n"))
                                (lines/slice t b (:end-line d)))))
                       ds (rest ds)))
           (let [tail (lines/slice t (inc (:end-line (last ds))) (count ls))]
             (when (seq tail) (str "\n" tail)))))))))

(defn replace-decl
  "Replace the declaration at `line` in `source` with `new-text`."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line opts)]
     (cond
       (:error ext) ext
       (:constructor ext) (edited source #(constructor/replace-in source (:constructor ext) new-text))
       :else (edited source #(splice source ext (decl-text new-text)))))))

(defn replace-decl-with
  "Replace the declaration at `line` with the rendering of `node`."
  [source line node]
  (replace-decl source line (render/render node) nil))

(defn insert-decl-after
  "Insert `new-text` as a declaration following the one at `line`.

   Separated by `lines/separator-lines` blank lines, because elm-format
   normalises top-level spacing to exactly that and any other count produces
   source the oracle rewrites."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line opts)]
     (cond
       (:error ext) ext
       (:constructor ext) (edited source #(constructor/insert-after source (:constructor ext) new-text))
       :else
       (edited source
               #(lines/splice source (inc (:end-line ext)) (:end-line ext)
                              (str (apply str (repeat lines/separator-lines "\n"))
                                   (decl-text new-text))))))))

(defn delete-decl
  "Remove the declaration beginning at `line`, together with the blank lines
   that separated it from its neighbour.

   The last declaration of a file takes the blank lines ABOVE it: the run
   below it is only the empty line after the final newline, which stays."
  ([source line] (delete-decl source line nil))
  ([source line opts]
   (let [ext (decl-extent source line opts)]
     (cond
       (:error ext) ext

       (:constructor ext)
       (let [out (constructor/delete-from source (:constructor ext))]
         (if (:error out) out (edited source (constantly out))))

       :else
       (let [{:keys [start-line end-line]} ext
             [a b] (lines/with-separator source start-line end-line)
             [a b] (if (>= b (lines/line-count source))
                     [(- start-line (lines/blank-run-before source start-line)) end-line]
                     [a b])]
         (edited source #(splice source {:start-line a :end-line b} nil)))))))

;; =============================================================================
;; The module gate
;; =============================================================================

(defn- gate
  "Run one module gate and report it as a named verdict.

   `:gate` is a STRING and `:ok` is unsuffixed, because that is how
   hive-shape's CheckAnswer spells them."
  [id root args]
  (try
    (let [{:keys [exit out err]} (apply sh/sh (concat args [:dir (str root)]))]
      {:gate id
       :ok (zero? exit)
       :output (str/trim (str (or err "") (or out "")))})
    (catch java.io.IOException e
      {:gate id :ok false :output (str (ex-message e))})))

(defn elm-files
  "Every .elm file under `root`, relative, skipping elm-stuff."
  [root]
  (let [base (io/file root)]
    (->> (file-seq base)
         (filter #(.isFile ^java.io.File %))
         (filter #(str/ends-with? (str %) ".elm"))
         (remove #(str/includes? (str %) "/elm-stuff/"))
         (mapv #(str (.relativize (.toPath base) (.toPath ^java.io.File %)))))))

(defn- project-modules
  "Every .elm module under the `source-directories` the elm.json at `root`
   names, absolute, elm-stuff skipped, each once."
  [root]
  (->> (index/source-dirs root)
       (mapcat (fn [dir]
                 (let [base (io/file root dir)]
                   (when (.isDirectory base)
                     (map #(.getPath (.getCanonicalFile (io/file base %))) (elm-files base))))))
       distinct
       vec))

(defn- write-check
  "Compile, for each Elm project owning one of `files` (nearest elm.json
   above the file), EVERY module under its source-directories in one
   `elm make`, so a module broken by an edit to what it imports is reported.
   A file with no elm.json above it answers that Failure; any other Failure
   answers for all. Else one CheckAnswer with `:problems` and `:roots`."
  [files opts]
  (let [roots (map elmmake/project-root files)]
    (if-let [orphan (some (fn [[f r]] (when (nil? r) f)) (map vector files roots))]
      {:error (str "no elm.json at or above " orphan ", so it was not compiled")
       :reason :elm-json-absent}
      (reduce (fn [acc root]
                (let [a (elmmake/check-project root (project-modules root) opts)]
                  (if (:error a)
                    (reduced a)
                    (-> acc
                        (update :ok #(and % (:ok a)))
                        (update :runs into (:runs a))
                        (update :problems into (:problems a))
                        (update :roots conj root)
                        (assoc :parser (:parser a))))))
              {:ok true :runs [] :problems [] :roots []}
              (distinct roots)))))

(defn check-module
  "Run Elm's own gates over `root` after `files` changed, and name the gate
   that refused.

   Gates run in cost order and stop at the first refusal. `:skip-compile?`
   drops the expensive one. Answers hive-shape's CheckAnswer.

   With `:write-check? true`, `root` is ignored: each of `files` (absolute)
   is compiled alone in the project its nearest elm.json names, bounded by
   `:timeout-ms`, and the answer carries structured `:problems`, or a
   Failure naming :elm-json-absent, :elm-absent or :timeout."
  [root files opts]
  (if (:write-check? opts)
    (write-check files opts)
    (let [srcs (elm-files root)
          candidates (cond-> [["format" (into [(elmformat/command) "--validate"] srcs)]]
                       (and (not (:skip-compile? opts)) (seq srcs))
                       (conj ["make" (into ["elm" "make" "--output=/dev/null"] srcs)]))]
      (loop [[[id args] & more] candidates, ran []]
        (if (nil? id)
          {:ok true :runs ran}
          (let [v (gate id root args)
                ran' (conj ran v)]
            (if (:ok v)
              (recur more ran')
              {:ok false :runs ran' :failed id})))))))
