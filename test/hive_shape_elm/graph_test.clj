(ns hive-shape-elm.graph-test
  "Calls, usage, tests and imports, resolved: `test/golden/elmgraph` holds one
   declaration per rule. The expected edges are written out by hand; the
   project itself compiles under elm 0.19.3.

   Packages are read from `test/golden/elmhome`, a cache holding only names,
   so no test reads the machine's own ELM_HOME."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.packages :as packages]
            [hive-shape-elm.index :as index]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.refs :as refs]
            [hive-shape.lang.schema :as ls]))

(def root "test/golden/elmgraph")
(def elm-home "test/golden/elmhome")

(defn ast? [] (parse/available?))

(defmacro with-packages [& body]
  `(binding [packages/*elm-home* elm-home] ~@body))

(def golden (delay (with-packages (index/index-module root {}))))

(defn- edges-from
  "#{[to rel]} of the edges leaving `id`."
  [answer id]
  (into #{} (comp (filter #(= id (:from %))) (map (juxt :to :rel))) (:edges answer)))

(defn- project!
  "Write `{path text}` under a fresh directory, call `f` with it, remove it."
  [files f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "elm-graph" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (doseq [[p text] files]
        (io/make-parents (io/file dir p))
        (spit (io/file dir p) text))
      (with-packages (f (str dir)))
      (finally (run! #(.delete ^java.io.File %) (reverse (file-seq dir)))))))

(def elm-json
  (str "{\"type\":\"application\",\"source-directories\":[\"src\"],\"elm-version\":\"0.19.3\","
       "\"dependencies\":{\"direct\":{\"elm/core\":\"1.0.5\"},\"indirect\":{}},"
       "\"test-dependencies\":{\"direct\":{},\"indirect\":{}}}"))

(defn- sites-of [dir id] (:sites (refs/refs dir id {})))
(defn- at [s] ((juxt :file :line :col) s))

;; =============================================================================
;; Shape of the answer
;; =============================================================================

(def carto-labels
  "The labels hive-carto keeps; a row with any other is dropped."
  #{"Function" "Method" "Struct" "Interface" "Type" "Class" "Variable" "Constant" "Module"})

(deftest ^:toolchain the-answer-conforms-and-every-row-lands
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [ids (into #{} (map :id) (:nodes @golden))]
      (is (ls/valid-index-answer? @golden) (pr-str (ls/explain-index-answer @golden)))
      (is (= [] (:errors @golden)))
      (is (every? (comp carto-labels :label) (:nodes @golden)))
      (is (every? #(= (:id %) (str (:module %) "/" (:name %))) (:nodes @golden))
          "a consumer addresses a node by module and name, which must be its id")
      (testing "both ends of every edge are nodes, and every edge states its grade"
        (is (every? #(and (ids (:from %)) (ids (:to %))) (:edges @golden)))
        (is (every? :confidence (:edges @golden)))))))

(deftest ^:toolchain labels-and-positions
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [node (into {} (map (juxt :id identity)) (:nodes @golden))]
      (is (= {"Shape/*module*" "Module" "Shape/Point" "Type" "Shape/Msg" "Type"
              "Shape/Msg.Move" "Function" "Shape/Msg.Stop" "Constant" "Shape/area" "Function"}
             (into {} (map (juxt identity (comp :label node)))
                   ["Shape/*module*" "Shape/Point" "Shape/Msg" "Shape/Msg.Move" "Shape/Msg.Stop" "Shape/area"])))
      (is (= "Msg" (:parent (node "Shape/Msg.Move"))))
      (is (= "Point -> Int" (:signature (node "Shape/area"))))
      (is (= "A point." (:doc (node "Shape/Point"))))
      (is (true? (:exported (node "Shape/Msg.Move"))) "Msg(..) lets the constructors out")
      (is (false? (:exported (node "Shape/Opaque.Opaque"))) "Opaque alone does not")
      (is (false? (:exported (node "Shape/secret")))))))

;; =============================================================================
;; Edges, rule by rule
;; =============================================================================

(deftest ^:toolchain imports-join-modules
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (is (= #{["Main/*module*" "Data.Open/*module*" 3] ["Main/*module*" "Shape/*module*" 4]
             ["Main/*module*" "Shape.Extra/*module*" 5] ["ShapeTests/*module*" "Shape/*module*" 4]}
           (into #{} (comp (filter #(= :imports (:rel %))) (map (juxt :from :to :line)))
                 (:edges @golden)))
        "leaving from a real node, on the import's own line; Expect and Test are packages")))

(def expected-edges
  {"Main/total" #{["Shape/area" :calls] ["Shape/origin" :usage]
                 ["Shape.Extra/scale" :calls] ["Data.Open/helper" :calls]}
   "Main/applied" #{["Shape/norm" :calls] ["Shape/origin" :usage]}
   "Main/composed" #{["Shape/area" :calls] ["Shape.Extra/scale" :calls] ["Shape/Point" :usage]}
   "Main/handed" #{["Data.Open/helper" :usage]}
   "Main/shadowArg" #{}
   "Main/shadowLet" #{}
   "Main/shadowCase" #{}
   "Main/update" #{["Shape/Msg" :usage] ["Data.Open/Tag" :usage] ["Shape/Msg.Move" :usage]
                   ["Shape/Msg.Stop" :usage] ["Data.Open/Tag.Hot" :usage] ["Data.Open/Tag.Cold" :usage]}
   "Main/build" #{["Shape/Msg" :usage] ["Shape/Msg.Move" :calls] ["Shape/Point" :calls]}
   "Shape/make" #{["Shape/Opaque" :usage] ["Shape/Opaque.Opaque" :usage]}
   "Shape/origin" #{["Shape/Point" :calls]}
   "Shape/hidden" #{["Shape/secret" :usage]}
   "Shape/Msg" #{["Shape/Point" :usage]}
   "Shape.Extra/double" #{["Shape.Extra/scale" :calls]}
   "ShapeTests/suite" #{["Shape/area" :calls] ["Shape/area" :tests] ["ShapeTests/fixture" :usage]}})

(deftest ^:toolchain every-rule-has-its-edges-and-no-others
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (doseq [[id expected] expected-edges]
      (is (= expected (edges-from @golden id)) id))))

(deftest ^:toolchain calls-are-all-accounted-for
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [{:keys [call-sites] :as stats} (:stats @golden)
          parts (dissoc (into {} (filter #(str/starts-with? (name (key %)) "calls-")) stats) :call-sites)]
      (is (= call-sites (reduce + (vals parts))) "each call site counted once")
      (is (= 1 (:calls-no-name stats)) "the lambda in `composed` is a call of no name")
      (is (zero? (:calls-not-found stats 0))))))

;; =============================================================================
;; What cannot be known is not guessed
;; =============================================================================

(deftest ^:toolchain a-package-that-is-not-there-costs-names-never-edges
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (project!
     {"elm.json" (str/replace elm-json "\"elm/core\"" "\"acme/open\":\"1.0.0\",\"elm/core\"")
      "src/A.elm" "module A exposing (..)\n\n\nown =\n    1\n"
      "src/M.elm" (str "module M exposing (..)\n\nimport A exposing (..)\nimport Acme exposing (..)\n\n\n"
                       "x =\n    own\n\n\ny =\n    mystery 1\n\n\nz =\n    x\n")}
     (fn [dir]
       (let [a (index/index-module dir {})
             e (into {} (map (juxt (juxt :from :to) identity)) (:edges a))]
         (is (some #(str/includes? % "acme/open") (:errors a)) "the absent package is named")
         (is (= 0.9 (:confidence (e ["M/x" "A/own"]))) "Acme could expose `own` too")
         (is (= 1.0 (:confidence (e ["M/z" "M/x"]))) "the module's own name needs no import")
         (is (= #{} (edges-from a "M/y")))
         (is (= 1 (get-in a [:stats :calls-unread-module]))))))))

(deftest ^:toolchain a-name-two-imports-supply-is-no-edge
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (project!
     {"elm.json" elm-json
      "src/A.elm" "module A exposing (f)\n\n\nf =\n    1\n"
      "src/B.elm" "module B exposing (f)\n\n\nf =\n    2\n"
      "src/M.elm" (str "module M exposing (..)\n\nimport A exposing (..)\nimport B exposing (..)\n\n\n"
                       "x =\n    f\n\n\ny =\n    A.f\n")}
     (fn [dir]
       (let [a (index/index-module dir {})]
         (is (= #{} (edges-from a "M/x")) "elm make rejects it: AMBIGUOUS NAME")
         (is (= #{["A/f" :usage]} (edges-from a "M/y")))
         (is (= [["src/A.elm" 4 1] ["src/A.elm" 1 20] ["src/M.elm" 8 5] ["src/M.elm" 12 7]]
                (map at (sites-of dir "A/f"))))
         (is (= [0.5] (keep #(when (= ["src/M.elm" 8 5] (at %)) (:confidence %)) (sites-of dir "A/f")))
             "refs shows the site, below what a rename splices"))))))

(deftest ^:toolchain two-projects-under-one-root-keep-their-own-main
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (project!
     (into {} (for [d ["one" "two"]
                    [p t] {"elm.json" elm-json
                           "src/Util.elm" "module Util exposing (u)\n\n\nu =\n    1\n"
                           "src/Main.elm" "module Main exposing (main)\n\nimport Util\n\n\nmain =\n    Util.u\n"}]
                [(str d "/" p) t]))
     (fn [dir]
       (let [a (index/index-module dir {})]
         (is (= #{["Util/u" :usage]} (edges-from a "Main/main")))
         (is (= #{["Util/u~2" :usage]} (edges-from a "Main/main~2"))
             "the second Main imports the Util beside it, not the first")
         (is (every? #(= 1.0 (:confidence %)) (:edges a))))))))

;; =============================================================================
;; refs
;; =============================================================================

(deftest ^:toolchain refs-and-the-index-agree
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (with-packages
      (doseq [{:keys [id name]} (:nodes @golden) :when (not= "*module*" name)]
        (let [a (refs/refs root id {})
              lines (into #{} (map (juxt :file :line)) (:sites a))
              file-of (into {} (map (juxt :id :file)) (:nodes @golden))]
          (is (ls/valid-refs-answer? a) id)
          (is (= [:def] (keep #(#{:def} (:kind %)) (:sites a))) id)
          (is (every? :confidence (:sites a)) id)
          (doseq [e (:edges @golden) :when (= id (:to e))]
            (is (contains? lines [(file-of (:from e)) (:line e)])
                (str "edge " (:from e) " -> " id " has no site on its line"))))))))

(deftest ^:toolchain every-site-slices-to-the-name
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (with-packages
      (let [text (memoize #(str/split (slurp (io/file root %)) #"\n" -1))]
        (doseq [id ["Shape/area" "Shape/Point" "Shape/Msg.Move" "Data.Open/Tag.Hot" "Shape/origin"]
                {:keys [file line col end-col] nm :text} (sites-of root id)]
          (is (= nm (subs (nth (text file) (dec line)) (dec col) (dec end-col)))
              (str id " at " file ":" line " (an emoji on the line shifts no column)")))))))

(deftest ^:toolchain refs-finds-what-a-rename-must-touch
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (with-packages
      (let [area (into #{} (map (juxt :file :line)) (sites-of root "Shape/area"))
            point (into #{} (map (juxt :file :line)) (sites-of root "Shape/Point"))]
        (testing "definition, signature, exposing, @docs, import list, uses; never a shadowing local"
          (is (set/subset? #{["src/Main.elm" 4] ["src/Main.elm" 13]} area))
          (is (= #{2 8 33 34} (into #{} (comp (filter #(= "src/Shape.elm" (first %))) (map second)) area))
              "exposing, @docs, signature, name")
          (is (empty? (filter (fn [[f l]] (and (= "src/Main.elm" f) (<= 34 l 60))) area))))
        (testing "a record alias is a type and a function"
          (is (contains? point ["src/Main.elm" 23]) "the type")
          (is (contains? point ["src/Main.elm" 72]) "the function"))))))

(deftest ^:toolchain refs-refuses-by-name
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (with-packages
      (is (= :refs/not-a-declaration (:error (refs/refs root "Shape/*module*" {}))))
      (is (= :refs/not-found (:error (refs/refs root "Shape/nope" {}))))
      (is (= :refs/unreadable-id (:error (refs/refs root "nope" {})))))))
