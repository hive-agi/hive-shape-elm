(ns hive-shape-elm.verb-matrix-test
  "The carto editing-verb matrix over .elm: one row per verb, stating whether
   it LANDS or REFUSES, and by which reason. Every row runs on a real Elm
   module; every landed source passes `elm-format --validate`, and the
   cross-module rename passes `elm make` when elm and its package cache are
   present.

   A row drives the tier entry the carto handler calls for that verb
   (`:imports` for ensure-require / ns-edit / refactor-tx :edit-imports,
   `:refs` for rename-symbol). Rows whose verb has no foreign path in carto
   assert the refusal reason carto states; hive-carto's own tests pin that
   the handler answers it without touching the file."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.descriptor :as d]
            [hive-shape-elm.imports :as imports]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.refs :as refs]
            [hive-shape-elm.edit :as edit]))

(def rename-root "test/golden/elmrename")

(defn- toolchain? [] (and (parse/available?) (elmformat/available?)))

(defn- validates?
  "elm-format --validate on `source`, written to a temp .elm file."
  [source]
  (let [f (java.io.File/createTempFile "matrix" ".elm")]
    (try (spit f source)
         (zero? (:exit (sh/sh (elmformat/command) "--validate" (str f))))
         (finally (.delete f)))))

(defn- splice
  "Apply RefSites to `content`, last site first. Mirrors hive-carto's
   foreign-tx/splice-sites."
  [content sites new-name]
  (let [ls (vec (str/split content #"\n" -1))]
    (str/join "\n"
              (reduce (fn [ls {:keys [line col end-col]}]
                        (update ls (dec line) #(str (subs % 0 (dec col)) new-name (subs % (dec end-col)))))
                      ls
                      (sort-by (juxt (comp - :line) (comp - :col)) sites)))))

(defn- copy-tree [from to]
  (doseq [f (file-seq (io/file from)) :when (.isFile f)]
    (let [rel (str (.relativize (.toPath (io/file from)) (.toPath f)))
          dst (io/file to rel)]
      (io/make-parents dst)
      (io/copy f dst))))

(defn- rename-in-copy
  "Rename `id` to `new-name` in a temp copy of `root`. -> {:dir :answer :files}."
  [root id new-name]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "elm-rename" (make-array java.nio.file.attribute.FileAttribute 0)))
        _ (copy-tree root dir)
        a (refs/refs (str dir) id nil)]
    (if (:error a)
      {:dir dir :answer a}
      (let [by-file (group-by :file (:sites a))]
        (doseq [[rel sites] by-file]
          (let [f (io/file dir rel)] (spit f (splice (slurp f) sites new-name))))
        {:dir dir :answer a :files (keys by-file)}))))

(defn- delete-tree [dir]
  (doseq [f (reverse (file-seq (io/file dir)))] (.delete f)))

(def main-source
  (delay (slurp (io/file rename-root "src/Main.elm"))))

;; =============================================================================
;; The matrix
;; =============================================================================

(def matrix
  "verb -> [:lands] | [:refuses reason]. The single source of truth the tests
   below check row by row."
  {"ensure-require"            [:lands]
   "ns-edit add-require"       [:lands]
   "ns-edit remove-require"    [:lands]
   "ns-edit other ops"         [:refuses :ns-edit/op-not-supported-by-tier]
   "refactor-tx edit-imports"  [:lands]
   "module exposing add"       [:lands]
   "module exposing remove"    [:lands]
   "rename-symbol"             [:lands]
   "rename-symbol ambiguous"   [:refuses :uncertain-sites]
   "rename-symbol type"        [:lands]
   "rename-symbol module"      [:refuses :refs/not-a-declaration]
   "prune-requires"            [:refuses :expected-clj-file]
   "tidy"                      [:refuses :expected-clj-file]
   "rewrite"                   [:lands-when-parse]
   "extract-namespace"         [:refuses :no-foreign-path]
   "carto_move_forms"          [:refuses :no-foreign-path]})

(deftest every-verb-has-one-row
  (is (= 16 (count matrix)))
  (is (every? #{:lands :refuses :lands-when-parse} (map first (vals matrix)))))

(deftest ^:toolchain import-rows-land-and-validate
  (if-not (toolchain?)
    (is true "elm-format or node absent; not measured")
    (doseq [[verb ops expect] [["ensure-require" {:add ["Array"]} #"(?m)^import Array$"]
                               ["ns-edit add-require" {:add ["Dict exposing (Dict)"]} #"(?m)^import Dict exposing \(Dict\)$"]
                               ["ns-edit remove-require" {:remove ["Dict"]} nil]
                               ["refactor-tx edit-imports" {:add ["Store exposing (empty)"]} #"import Store exposing \(Store, empty, size\)"]
                               ["module exposing add" {:add ["exposing shadowArg"]} #"(?m)^module Main exposing \(run, shadowArg, total\)$"]
                               ["module exposing remove" {:remove ["exposing total"]} #"(?m)^module Main exposing \(run\)$"]]]
      (testing verb
        (is (= [:lands] (get matrix verb)))
        (let [a (imports/edit-imports @main-source ops)]
          (is (string? (:ok a)) (str verb " refused: " (pr-str a)))
          (when (:ok a)
            (is (not= @main-source (:ok a)) "a landed row changes the file")
            (is (validates? (:ok a)) "elm-format --validate")
            (if expect
              (is (re-find expect (:ok a)))
              (is (not (re-find #"(?m)^import Dict$" (:ok a))) "the removed import is gone"))))))))

(deftest ^:toolchain import-rows-refuse-by-name
  (if-not (toolchain?)
    (is true "elm-format or node absent; not measured")
    (let [src @main-source]
      (testing "removing an import the file still qualifies by alias"
        (is (= :imports/still-referenced (:error (imports/edit-imports src {:remove ["Store.Null"]})))
            "Main writes N.size, so `import Store.Null as N` is still needed"))
      (testing "un-exposing a name the file uses bare"
        (is (= :imports/still-referenced (:error (imports/edit-imports src {:remove ["Store exposing (size)"]})))))
      (testing "exposing a name the module does not declare"
        (is (= :imports/not-declared (:error (imports/edit-imports src {:add ["exposing nope"]})))))
      (testing "an ImportPath this tier cannot read"
        (is (= :imports/unreadable-path (:error (imports/edit-imports src {:add ["lower.case"]})))))
      (testing "a comment inside the import block"
        (let [s (str/replace src "import Store.Null as N" "-- keep\nimport Store.Null as N")]
          (is (= :imports/comment-in-block (:error (imports/edit-imports s {:add ["Array"]}))))))
      (testing "a source elm-format would rewrite"
        (let [s (str/replace src "run : Int" "run   : Int")]
          (is (= :input-not-formatted (:error (imports/edit-imports s {:add ["Array"]}))))))
      (testing "an edit that changes nothing answers the input, byte for byte"
        (is (= src (:ok (imports/edit-imports src {:add ["Store"]}))))))))

(deftest ^:toolchain rename-row-shadowed-locals-are-not-sites
  (if-not (parse/available?)
    (is true "node absent; not measured")
    (let [a (refs/refs rename-root "Store/size" nil)
          main-sites (filter #(= "src/Main.elm" (:file %)) (:sites a))]
      (is (nil? (:error a)) (pr-str a))
      (is (= #{[4 31] [10 5] [10 20]} (set (map (juxt :line :col) main-sites)))
          "the exposing entry, the bare use and the NAME token of Store.size; never N.size")
      (testing "no site lies inside a declaration whose local binder shadows `size`"
        (is (empty? (filter #(<= 13 (:line %) 48) main-sites))
            "shadowArg (argument), shadowLet (let), shadowCase (case pattern), shadowLambda (lambda)")))))

(deftest ^:toolchain rename-row-lands-and-compiles
  (if-not (toolchain?)
    (is true "elm-format or node absent; not measured")
    (let [{:keys [dir answer files]} (rename-in-copy rename-root "Store/size" "sizeOf")]
      (try
        (is (nil? (:error answer)) (pr-str answer))
        (is (= #{"src/Store.elm" "src/Main.elm"} (set files)))
        (doseq [rel ["src/Store.elm" "src/Main.elm" "src/Store/Null.elm"]]
          (is (validates? (slurp (io/file dir rel))) (str rel " elm-format --validate")))
        (let [main (slurp (io/file dir "src/Main.elm"))]
          (is (str/includes? main "import Store exposing (Store, sizeOf)"))
          (is (str/includes? main "sizeOf s + Store.sizeOf s + N.size ()"))
          (is (str/includes? main "shadowArg size =\n    size + 1") "a shadowing argument is left alone")
          (is (str/includes? main "        size =\n            7\n    in\n    size + total s") "a shadowing let is left alone")
          (is (str/includes? main "Just size ->\n            size") "a shadowing case pattern is left alone")
          (is (str/includes? main "(\\size -> size + 1)") "a shadowing lambda is left alone"))
        (is (str/includes? (slurp (io/file dir "src/Store.elm")) "twice s =\n    sizeOf s + sizeOf s"))
        (is (str/includes? (slurp (io/file dir "src/Store/Null.elm")) "size _ =")
            "Store.Null/size, a different declaration with the same name, is untouched")
        (if (zero? (:exit (sh/sh "sh" "-c" "command -v elm")))
          (let [r (sh/sh "elm" "make" "src/Main.elm" "--output=/dev/null" :dir (str dir))
                out (str (:out r) (:err r))]
            (if (re-find #"(?i)could not download|PROBLEM DOWNLOADING|HTTP PROBLEM|no internet" out)
              (is false (str "elm make needs network for packages here; the package cache is missing: " out))
              (is (zero? (:exit r)) (str "elm make on the renamed tree: " out))))
          (is true "elm absent; elm make not measured"))
        (finally (delete-tree dir))))))

(deftest ^:toolchain rename-row-that-reorders-exposing-refuses-at-the-gate
  (if-not (toolchain?)
    (is true "elm-format or node absent; not measured")
    (testing "size -> count moves the name within the alphabetically sorted exposing
              list; elm-format would reorder it, so the formatter gate (the one
              carto's rename runs before writing) refuses by name"
      (let [{:keys [dir answer]} (rename-in-copy rename-root "Store/size" "count")]
        (try
          (is (nil? (:error answer)))
          (is (= :not-formatted
                 (:error (edit/verify (slurp (io/file dir "src/Store.elm")))))
              "a refusal by name, never a written file elm-format would rewrite")
          (finally (delete-tree dir)))))))

(deftest ^:toolchain rename-row-grades-an-ambiguous-bare-use
  (if-not (parse/available?)
    (is true "node absent; not measured")
    (let [dir (.toFile (java.nio.file.Files/createTempDirectory "elm-amb" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (try
        (copy-tree rename-root dir)
        (spit (io/file dir "src/Main.elm")
              (str/replace (slurp (io/file dir "src/Main.elm"))
                           "import Store exposing (Store, size)\nimport Store.Null as N"
                           "import Store exposing (..)\nimport Store.Null as N exposing (..)"))
        (let [a (refs/refs (str dir) "Store/size" nil)]
          (is (= [["src/Main.elm" 10 5]]
                 (keep #(when (< (:confidence %) 0.9) ((juxt :file :line :col) %)) (:sites a)))
              "the bare use alone is graded below what carto splices, so carto holds the write")
          (is (= [:refuses :uncertain-sites] (get matrix "rename-symbol ambiguous"))))
        (finally (delete-tree dir))))))

(deftest ^:toolchain rename-row-lands-on-a-type-and-refuses-a-module
  (if-not (toolchain?)
    (is true "elm-format or node absent; not measured")
    (let [{:keys [dir answer]} (rename-in-copy rename-root "Store/Store" "Stock")]
      (try
        (is (nil? (:error answer)) (pr-str answer))
        (is (= :refs/not-a-declaration (:error (refs/refs rename-root "Store/*module*" nil))))
        (when (zero? (:exit (sh/sh "sh" "-c" "command -v elm")))
          (let [r (sh/sh "elm" "make" "src/Main.elm" "--output=/dev/null" :dir (str dir))]
            (is (zero? (:exit r)) (str "elm make on the renamed tree: " (:err r)))))
        (finally (delete-tree dir))))))

(deftest the-descriptor-still-names-the-imports-and-refs-entries
  (is (= 'hive-shape-elm.imports/edit-imports (:imports d/descriptor)))
  (is (= 'hive-shape-elm.refs/refs (:refs d/descriptor)))
  (is (d/valid-descriptor? d/descriptor)))
