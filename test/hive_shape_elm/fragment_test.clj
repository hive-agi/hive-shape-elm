(ns hive-shape-elm.fragment-test
  "A declaration cut out of a module, without its header, as a positional
   edit and read-form hand it to `:parse`; and edit text with or without a
   trailing newline.

   `cut` and `starts-at` restate what hive-carto's foreign-form does with
   the tier's `:extent` and `:parse` entries, without depending on it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.edit :as edit]
            [hive-shape-elm.parse :as parse]))

(def module-source
  "elm-format-clean, with a doc-commented type alias, a custom type, and
   functions with signatures."
  (str "module Store exposing (Store, empty, save, size)\n"
       "\n"
       "{-| A store.\n"
       "-}\n"
       "\n"
       "import Dict exposing (Dict)\n"
       "\n"
       "\n"
       "{-| What the store holds.\n"   ;; 9
       "-}\n"
       "type alias Store =\n"          ;; 11
       "    Dict String String\n"      ;; 12
       "\n"
       "\n"
       "type Outcome\n"                ;; 15
       "    = Saved\n"
       "    | Rejected String\n"       ;; 17
       "\n"
       "\n"
       "empty : Store\n"               ;; 20
       "empty =\n"
       "    Dict.empty\n"              ;; 22
       "\n"
       "\n"
       "save : String -> String -> Store -> Store\n" ;; 25
       "save k v s =\n"
       "    Dict.insert k v s\n"       ;; 27
       "\n"
       "\n"
       "size : Store -> Int\n"         ;; 30
       "size s =\n"
       "    Dict.size s\n"))           ;; 32

(defn ast? [] (parse/available?))
(defn fmt? [] (elmformat/available?))

(defn cut
  "The text of the declaration `line` addresses, cut at the tier's extent."
  [source line]
  (let [e (edit/decl-extent source line)]
    (if (:error e) e (lines/slice source (:start-line e) (:end-line e)))))

(defn starts-at
  "The first declaration `:parse` answers for the text cut at `line`, or the
   refusal."
  [source line]
  (let [t (cut source line)]
    (if (map? t)
      t
      (let [p (parse/parse t)]
        (if (:error p) p (first (:decls p)))))))

;; =============================================================================
;; Parse
;; =============================================================================

(deftest ^:toolchain a-bare-declaration-parses
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [p (parse/parse "size : Store -> Int\nsize s =\n    Dict.size s")
          d (first (:decls p))]
      (is (nil? (:error p)) (str "a header-less declaration was refused: " (pr-str p)))
      (is (true? (:fragment? p)))
      (is (= "size" (:name d)))
      (is (= 1 (:line d)) "lines are relative to the fragment, not the synthesized header")
      (is (= 3 (:end-line d)))
      (is (= 2 (:name-line d)))
      (is (= "size : Store -> Int\nsize s =\n    Dict.size s" (:src d))
          ":src is sliced from the fragment itself"))))

(deftest ^:toolchain a-doc-comment-stays-with-its-declaration
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [p (parse/parse "{-| What the store holds.\n-}\ntype alias Store =\n    Dict String String")
          d (first (:decls p))]
      (is (= "Store" (:name d)))
      (is (= 1 (:line d)) "the doc comment is the declaration's first line, not the module's doc")
      (is (= 4 (:end-line d)))
      (is (= 3 (:name-line d))))))

(deftest ^:toolchain fragments-of-every-top-level-kind-parse
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (doseq [[src nm] [["type Outcome\n    = Saved\n    | Rejected String" "Outcome"]
                      ["port send : String -> Cmd msg" "send"]
                      ["x =\n    1\n\n\ny =\n    2" "x"]]]
      (let [p (parse/parse src)]
        (is (= nm (:name (first (:decls p)))) (str "fragment " (pr-str src) ": " (pr-str p)))
        (is (= 1 (:line (first (:decls p)))))))))

(deftest ^:toolchain a-body-line-alone-is-still-refused
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (is (= :elmast/parse-failed (:error (parse/parse "    Dict.size s"))))))

(deftest ^:toolchain a-whole-module-parses-exactly-as-before
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [p (parse/parse module-source)]
      (is (nil? (:fragment? p)))
      (is (= "Store" (:module p)))
      (is (= ["Dict"] (:imports p)))
      (is (= [["Store/Store" 9] ["Store/Outcome" 15] ["Store/Outcome.Saved" 16]
              ["Store/Outcome.Rejected" 17] ["Store/empty" 20] ["Store/save" 25] ["Store/size" 30]]
             (mapv (juxt :id :line) (:decls p)))
          "a type's constructors follow it"))))

(deftest ^:toolchain a-broken-module-is-not-retried-as-a-fragment
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (is (= :elmast/parse-failed
           (:error (parse/parse "module M exposing (..)\n\nx =\n")))
        "a source that declares a header is parsed as it is, never under a second one")))

;; =============================================================================
;; The extent, and what a positional address proves
;; =============================================================================

(deftest ^:toolchain a-declaration-start-cuts-to-text-that-parses-on-line-one
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (doseq [[line nm] [[9 "Store"] [15 "Outcome"] [20 "empty"] [25 "save"] [30 "size"]]]
      (let [d (starts-at module-source line)]
        (is (= nm (:name d)) (str "line " line ": " (pr-str d)))
        (is (= 1 (:line d)) (str "line " line " is a declaration start, so its offset is 0"))))))

(deftest ^:toolchain the-head-addresses-the-whole-declaration-doc-comment-included
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (doseq [line [9 10 11]]
        (is (= {:start-line 9 :end-line 12} (edit/decl-extent module-source line))
            (str "line " line " lies in the head of `Store`")))
      (is (= {:start-line 30 :end-line 32} (edit/decl-extent module-source 31))
          "the name line under a signature"))))

(deftest ^:toolchain a-body-line-or-blank-line-is-not-a-declaration
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (doseq [[line starts] [[12 9] [22 20] [27 25] [32 30]]]
        (let [a (edit/decl-extent module-source line)]
          (is (= :extent/body-line (:error a)) (str "line " line ": " (pr-str a)))
          (is (= starts (:starts-line a)))))
      (doseq [line [1 2 6 13 14 23]]
        (is (:error (edit/decl-extent module-source line))
            (str "line " line " is a header, import or blank line"))))))

;; =============================================================================
;; Trailing newline
;; =============================================================================

(deftest ^:toolchain edit-text-may-end-in-a-newline
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; not measured")
    (let [body "size : Store -> Int\nsize s =\n    Dict.size s + 0"
          new-decl "count : Store -> Int\ncount s =\n    Dict.size s"]
      (doseq [suffix ["" "\n" "\n\n"]]
        (let [rep (edit/replace-decl module-source 30 (str body suffix))
              ins (edit/insert-decl-after module-source 25 (str new-decl suffix))]
          (is (nil? (:error rep)) (str "replace with suffix " (pr-str suffix) ": " (pr-str rep)))
          (is (nil? (:error ins)) (str "insert with suffix " (pr-str suffix) ": " (pr-str ins)))
          (is (str/includes? (str (:source rep)) "Dict.size s + 0"))
          (is (str/includes? (str (:source ins)) "count s =")))))))

(deftest ^:toolchain several-declarations-in-one-text-land-formatted
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; not measured")
    (testing "a new declaration and the anchor's own text, joined by one blank line, as insert-before builds it"
      (let [anchor (cut module-source 30)
            a (edit/replace-decl module-source 30
                                 (str "isEmpty : Store -> Bool\nisEmpty s =\n    Dict.isEmpty s\n\n" anchor))]
        (is (nil? (:error a)) (pr-str a))
        (is (str/includes? (str (:source a)) "Dict.isEmpty s\n\n\nsize : Store -> Int"))))))

(deftest ^:toolchain the-last-declaration-deletes-clean
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; not measured")
    (let [a (edit/delete-decl module-source 30)]
      (is (nil? (:error a)) (pr-str a))
      (is (str/ends-with? (str (:source a)) "Dict.insert k v s\n"))
      (is (not (str/includes? (str (:source a)) "size s ="))))))

(deftest ^:toolchain the-fragment-tree-has-no-header
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (testing "no module definition, no imports, and no range above the fragment"
      (let [p (parse/parse "{- note -}\nf =\n    1")]
        (is (nil? (ast/module-name (:tree p))))
        (is (= [] (:imports p)))
        (is (every? #(pos? (first (:range %))) (:comments (:tree p))))))))
