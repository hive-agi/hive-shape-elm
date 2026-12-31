(ns hive-shape-elm.tck-test
  "Conformance against hive-shape's TCK, the oracle law, and the index and
   refs answers measured on the golden project.

   Tests marked `^:toolchain` shell out. elm-format is normally installed per
   project under `node_modules/.bin` rather than on PATH, so they report as
   passing-unmeasured unless `HIVE_SHAPE_ELM_FORMAT` names it: a missing
   toolchain is not a failing tier."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.ids :as ids]
            [hive-shape-elm.descriptor :as d]
            [hive-shape-elm.edit :as edit]
            [hive-shape-elm.imports :as imports]
            [hive-shape-elm.index :as index]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.policy.oracle :as oracle]
            [hive-shape-elm.port]
            [hive-shape-elm.refs :as refs]
            [hive-shape-elm.render :as render]
            [hive-shape.lang.tck :as tck]))

(def golden-root "test/golden/elmmod")

(def clean-source
  "elm-format-clean. `greet`, LAST so the line-addressed laws keep their
   lines, is the declaration the evidence laws refuse: `String` maps but
   `++` has no kernel head."
  "module Fixture exposing (add, greet, sub)\n\n\nadd : Int -> Int -> Int\nadd a b =\n    a + b\n\n\nsub : Int -> Int -> Int\nsub a b =\n    a - b\n\n\ngreet : String -> String\ngreet name =\n    \"hi \" ++ name\n")

(def fixture
  (let [decls (when (parse/available?) (:decls (parse/parse clean-source)))
        decl  (fn [n] (first (filter #(= n (:name %)) decls)))]
    (merge {:source clean-source
            :decl-line 4
            ;; A DISTINCT name, unlike the Zig and Rust fixtures. Inserting a
            ;; same-named declaration makes two `add`s, and elm-format collapses the
            ;; blank lines between consecutive declarations that share a name. Elm
            ;; would not compile that either, so the tier refusing it is correct and
            ;; the fixture is what has to differ.
            :new-text "mul : Int -> Int -> Int\nmul a b =\n    a * b"
            :absent-import "Definitely.Not.There"
            :root golden-root
            :ref-id "Store/save"}
           ;; Declaration VALUES as this tier's own :parse answers them, PRESENT
           ;; only when the AST helper answered: an absent key skips the evidence
           ;; laws, where a nil one would fail them for the wrong reason.
           (when-let [d (decl "add")] {:provable-decl d})
           (when-let [d (decl "greet")] {:unprovable-decl d}))))

(defn ast? [] (parse/available?))
(defn fmt? [] (elmformat/available?))

;; =============================================================================
;; The descriptor
;; =============================================================================

(deftest the-descriptor-conforms-to-hive-shapes-schema
  (is (d/valid-descriptor? d/descriptor))
  (is (= 17 (count (d/entry-symbols d/descriptor)))
      "every entry point hive-shape publishes is named, the two evidence entries included"))

(deftest elm-declares-a-block-comment-and-zig-does-not
  (testing "the field hive-shape had to widen for Zig is populated here"
    (is (= ["{-" "-}"] (get-in d/descriptor [:comment :block])))
    (is (= "--" (get-in d/descriptor [:comment :line])))))

;; =============================================================================
;; Conformance
;; =============================================================================

(deftest ^:toolchain the-tier-conforms-at-all-three-rungs
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; conformance was not measured")
    (let [r (tck/conform d/descriptor fixture)]
      (is (empty? (:skips r))
          (str "a skipped law is not a passed law: " (mapv :law (:skips r))))
      (is (= 35 (count (:runs r))) "every published law ran, the six evidence laws included")
      (is (:ok r) (str "failed: " (mapv :law (remove :ok (:runs r)))))
      (doseq [[rung t] (:rungs r)]
        (is (zero? (:failed t)) (str rung " had failures"))
        (is (zero? (:skipped t)) (str rung " had skips"))
        (is (pos? (:ran t)) (str rung " ran nothing"))))))

;; =============================================================================
;; The oracle
;; =============================================================================

(deftest the-formatter-is-never-consulted-for-a-render
  (is (= "f =\n    1" (render/render {:kind :elm/fn :src "f =\n    1"})))
  (is (= clean-source (render/render-file {:kind :elm/file :src clean-source}))))

(deftest verify-answers-the-source-when-the-oracle-changes-nothing
  (binding [edit/*formatter* (elmformat/identity-oracle)]
    (is (= clean-source (edit/verify clean-source)))))

(deftest an-edit-refuses-when-the-input-was-already-dirty
  (binding [edit/*formatter* (reify hive-shape-elm.port/IFormatter
                               (formatter-available? [_] true)
                               (format-source [_ s] {:source (str s "\n")}))]
    (let [a (edit/delete-decl clean-source 4)]
      (is (= :input-not-formatted (:error a))
          "the input is checked FIRST, so a caller learns which side was unclean"))))

(deftest ^:toolchain the-render-law-holds
  (if-not (fmt?)
    (is true "elm-format absent; the law was not measured")
    (let [r (oracle/law-holds? elmformat/oracle "module M exposing (..)\nf=1\n")]
      (is (:ok r) "(fmt (fmt s)) = (fmt s)"))))

(deftest ^:toolchain the-oracle-is-a-function-of-the-source-alone
  (if-not (fmt?)
    (is true "elm-format absent; not measured")
    (testing "unlike rustfmt, elm-format reads no config and no directory"
      (let [a (elmformat/format-source clean-source)
            b (elmformat/format-source clean-source)]
        (is (= (:source a) (:source b)))
        (is (= clean-source (:source a))
            "a clean source is its own formatting")))))

(deftest ^:toolchain elm-format-collapses-spacing-between-ADJACENT-same-named-declarations
  (if-not (fmt?)
    (is true "elm-format absent; not measured")
    (testing "the measured reason the TCK fixture must use a distinct name"
      (let [adjacent (str "module Fixture exposing (add, sub)\n\n\n"
                          "add : Int -> Int -> Int\nadd a b =\n    a + b\n\n\n"
                          "add : Int -> Int -> Int\nadd a b =\n    b + a\n\n\n"
                          "sub : Int -> Int -> Int\nsub a b =\n    a - b\n")
            f (:source (elmformat/format-source adjacent))]
        (is (not= adjacent f)
            "elm-format rewrites the separator between two ADJACENT `add` declarations")
        (is (str/includes? f "a + b\nadd : Int -> Int -> Int")
            "it removes the blank lines entirely, reading them as one group"))
      (testing "and leaves them alone when they are NOT adjacent"
        (let [apart (str clean-source "\n\nadd : Int -> Int -> Int\nadd a b =\n    b + a\n")]
          (is (= apart (:source (elmformat/format-source apart)))
              "so the trigger is adjacency, not the duplicate name by itself"))))))

(deftest ^:toolchain edits-land-and-still-verify
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; not measured")
    (let [rep (edit/replace-decl clean-source 4 "add : Int -> Int -> Int\nadd a b =\n    b + a")
          del (edit/delete-decl clean-source 4)
          ins (edit/insert-decl-after clean-source 4 "mul : Int -> Int -> Int\nmul a b =\n    a * b")]
      (is (str/includes? (:source rep) "b + a"))
      (is (not (str/includes? (:source del) "add a b")))
      (is (str/includes? (:source ins) "a * b"))
      (doseq [[label a] [["replace" rep] ["delete" del] ["insert" ins]]]
        (is (nil? (:error a)) (str label " produced source the oracle refuses"))
        (is (= (:source a) (edit/verify (:source a)))
            (str label " did not leave the file clean"))))))

(deftest ^:toolchain the-extent-is-read-from-the-ast-not-guessed
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (testing "any line of a declaration's HEAD resolves to the whole span"
        (is (= {:start-line 4 :end-line 6} (edit/decl-extent clean-source 4)))
        (is (= {:start-line 4 :end-line 6} (edit/decl-extent clean-source 5))
            "the name line, which a generic indexer reports as the start"))
      (testing "a body line is refused, and names the line the declaration starts on"
        (let [a (edit/decl-extent clean-source 6)]
          (is (= :extent/body-line (:error a)))
          (is (= 4 (:starts-line a)))))
      (testing ":within? resolves a body line to its declaration"
        (is (= {:start-line 4 :end-line 6} (edit/decl-extent clean-source 6 {:within? true}))
            "Elm has no terminator to count, so only the AST knows where it ends"))
      (is (= :extent/out-of-range (:error (edit/decl-extent clean-source 99)))))))

;; =============================================================================
;; The golden project
;; =============================================================================

(deftest ^:toolchain a-name-declared-in-two-modules-gets-two-ids
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)
          saves (->> (:nodes i) (filter #(= "save" (:name %))) (map :id) set)]
      (is (= #{"Store/save" "Store.Null/save"} saves)
          "a bare name is not an address, even in a language with no containers"))))

(deftest ^:toolchain every-indexed-id-is-unique
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)]
      (is (pos? (count (:nodes i))) "a vacuous index would make this meaningless")
      (is (ids/unique? (:nodes i))))))

(deftest ^:toolchain index-paths-are-relative-to-the-root
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module golden-root nil)]
      (is (every? #(not (str/starts-with? (str (:file %)) "/")) (:nodes i)))
      (is (every? #(not (str/includes? (str (:file %)) golden-root)) (:nodes i))))))

(deftest ^:toolchain import-edges-follow-the-contract
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [i (index/index-module "test/golden/elmrename" nil)
          ids (into #{} (map :id) (:nodes i))]
      (is (= #{["Main/*module*" "Store/*module*"] ["Main/*module*" "Store.Null/*module*"]}
             (into #{} (comp (filter #(= :imports (:rel %))) (map (juxt :from :to))) (:edges i)))
          ":rel :imports, from the importing module's own node")
      (is (every? #(and (ids (:from %)) (ids (:to %))) (:edges i)))
      (is (= (count (:edges i)) (get-in i [:stats :edges]))))))

(deftest ^:toolchain refs-resolves-exactly-one-definition
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [a (refs/refs golden-root "Store/save" nil)
          defs (filter (comp #{:def} :kind) (:sites a))]
      (is (= "save" (:name a)))
      (is (= 1 (count defs))
          "the def site is the NAME node, not the declaration's first line, which is its doc comment")
      (is (= 30 (:line (first defs)))))))

(deftest ^:toolchain a-site-slice-is-exactly-the-name
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [a (refs/refs golden-root "Store/save" nil)]
      (is (pos? (count (:sites a))) "a vacuous site list would pass this trivially")
      (doseq [s (:sites a)]
        (let [line (nth (str/split (slurp (str golden-root "/" (:file s))) #"\n" -1)
                        (dec (:line s)))]
          (is (= "save" (subs line (dec (:col s)) (dec (:end-col s))))
              (str "site at " (:file s) ":" (:line s) " does not slice to the name")))))))

(deftest ^:toolchain refs-is-ast-based-not-lexical
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (testing "a name inside a string or a comment is not a functionOrValue node"
      (let [src "module M exposing (f)\n\n\n{-| mentions save in a doc comment\n-}\nf : String\nf =\n    \"save\"\n"
            p (parse/parse src)
            sites (hive-shape-elm.calc.ast/references-to (:tree p) "save")]
        (is (empty? sites)
            "a lexical matcher would report two hits here; the AST reports none")))))

;; =============================================================================
;; Imports
;; =============================================================================

(deftest an-empty-import-edit-is-the-identity
  (let [src "module M exposing (..)\n\nimport Dict\n"]
    (is (= src (:ok (imports/edit-imports src {}))))))

(deftest import-ops-are-refused-by-hive-shapes-schema
  (is (= :imports/not-import-ops (:error (imports/edit-imports "" {:nonsense true})))))

(deftest removing-an-absent-import-is-not-an-error
  (let [src "module M exposing (..)\n\nimport Dict\n"]
    (is (= src (:ok (imports/edit-imports src {:remove ["Not.There"]}))))))

(deftest ^:toolchain an-added-import-lands-sorted
  (let [src "module M exposing (..)\n\nimport Dict\nimport Set\n"
        a (imports/edit-imports src {:add ["Array"]})]
    (if (and (ast?) (fmt?))
      (do
        (is (nil? (:error a)))
        (is (< (str/index-of (:ok a) "import Array")
               (str/index-of (:ok a) "import Dict"))
            "elm-format sorts the import block, so an appended import would be moved"))
      (is (keyword? (:error a)) "without the toolchain the edit refuses by name"))))
