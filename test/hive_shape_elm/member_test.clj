(ns hive-shape-elm.member-test
  "Constructors, Elm's one kind of member, read and edited by name and by
   line; and a structural rewrite that either matches or says why it cannot."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.edit :as edit]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.render :as render]
            [hive-shape-elm.rewrite :as rewrite]
            [hive-shape-elm.schema :as schema]
            [hive-shape.lang.unify :as unify]))

(def source
  (str "module Shape exposing (Id, Msg(..), twice)\n\n\n"
       "type Msg\n"                     ;; 4
       "    = Moved Int\n"              ;; 5
       "    | Sized\n"                  ;; 6
       "        { w : Int\n"
       "        , h : Int\n"
       "        }\n"                    ;; 9
       "    | Stopped\n"                ;; 10
       "\n\n"
       "type Id\n"                      ;; 13
       "    = Id Int\n"                 ;; 14
       "\n\n"
       "twice : Int -> Int\n"           ;; 17
       "twice n =\n"
       "    n * 2\n"))

(defn ast? [] (parse/available?))
(defn fmt? [] (elmformat/available?))

(deftest ^:toolchain parse-lists-constructors-under-their-type
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [ds (:decls (parse/parse source))]
      (is (= [["Msg" nil 4 10] ["Moved" "Msg" 5 5] ["Sized" "Msg" 6 9] ["Stopped" "Msg" 10 10]
              ["Id" nil 13 14] ["Id.Id" "Id" 14 14] ["twice" nil 17 19]]
             (mapv (juxt :name :container :line :end-line) ds))
          "`Id` alone stays the type; its constructor is `Id.Id`")
      (is (every? schema/node? ds))
      (is (= [true false] (map :exported (filter #(#{"Moved" "Id.Id"} (:name %)) ds)))))))

(deftest ^:toolchain a-constructor-line-addresses-the-constructor
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (doseq [[line extent] [[5 [5 5]] [6 [6 9]] [10 [10 10]] [14 [14 14]]]]
        (let [{:keys [start-line end-line]} (edit/decl-extent source line)
              text (str/join "\n" (subvec (str/split source #"\n") (dec start-line) end-line))
              d (first (:decls (parse/parse text)))]
          (is (= extent [start-line end-line]))
          (is (= 1 (:line d)) "the text cut there parses to a declaration on its first line")
          (is (= text (:src d) (render/render d)))))
      (is (= :extent/body-line (:error (edit/decl-extent source 7))) "inside a constructor")
      (is (= {:start-line 4 :end-line 10} (edit/decl-extent source 4)) "the type itself"))))

(deftest ^:toolchain constructors-are-edited-in-place
  (if-not (and (ast?) (fmt?))
    (is true "toolchain absent; not measured")
    (let [names (fn [a] (mapv :name (filter #(= "Msg" (:container %)) (:decls (parse/parse (:source a))))))]
      (testing "replacing one by its own text changes nothing"
        (doseq [line [5 6 10]
                :let [d (first (filter #(= line (:line %)) (rest (:decls (parse/parse source)))))]]
          (is (= source (:source (edit/replace-decl source line (:src d)))) (:name d))))
      (testing "text with or without its mark lands"
        (doseq [text ["Halted Int" "| Halted Int" "    | Halted Int\n"]]
          (is (= ["Moved" "Sized" "Halted"] (names (edit/replace-decl source 10 text)))))
        (is (= ["Went" "Sized" "Stopped"] (names (edit/replace-decl source 5 "Went")))))
      (testing "insert goes after the anchor"
        (is (= ["Moved" "Turned" "Sized" "Stopped"] (names (edit/insert-decl-after source 5 "Turned Int"))))
        (is (= ["Moved" "Sized" "Turned" "Stopped"] (names (edit/insert-decl-after source 6 "Turned")))))
      (testing "delete, the first one included"
        (is (= ["Sized" "Stopped"] (names (edit/delete-decl source 5))))
        (is (= ["Moved" "Stopped"] (names (edit/delete-decl source 6))))
        (is (= ["Moved" "Sized"] (names (edit/delete-decl source 10)))))
      (testing "a type cannot lose its only constructor"
        (is (= :edit/only-constructor (:error (edit/delete-decl source 14))))))))

;; =============================================================================
;; Rewrite
;; =============================================================================

(defn- rewritten
  "What hive-carto does with the entry: the rule over one declaration."
  [from to nm]
  (let [p (rewrite/pattern from {}) t (rewrite/pattern to {})
        d (first (filter #(= nm (:name %)) (:decls (parse/parse source))))
        {:keys [data hits]} (unify/rewrite [[(:node p) (:node t)]] d)]
    (when (pos? hits) (render/render data))))

(deftest ^:toolchain a-declaration-pattern-matches-and-renders
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (is (= "twice : Int -> Int\ntwice n =\n    n + n"
             (rewritten "twice : __t\ntwice __a =\n    n * 2" "twice : __t\ntwice __a =\n    n + n" "twice")))
      (is (nil? (rewritten "twice __a =\n    __b" "twice __a =\n    __b" "twice"))
          "the pattern names no signature, and the template would drop the one there is"))))

(deftest ^:toolchain what-can-never-match-is-refused
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (doseq [[snippet reason] {"n * 2" :pattern/not-a-declaration
                              "f __a 1" :pattern/not-a-declaration
                              "f x =\n    g __a 1" :pattern/partial-hole
                              "f =\n    1\n\n\ng =\n    2" :pattern/several-declarations
                              "" :pattern/blank}]
      (is (= reason (:error (rewrite/pattern snippet {}))) (pr-str snippet)))))
