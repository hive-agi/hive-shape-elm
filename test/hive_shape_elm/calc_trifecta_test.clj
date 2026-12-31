(ns hive-shape-elm.calc-trifecta-test
  "Golden + property + mutation over the CALCULATION stratum.

   That stratum can carry all three arms because it is pure fns of pure data
   held by real vars: the mutation arm rebinds a var root, so a local or a
   lambda cannot be a subject. Every mutant answers WITHOUT calling the fn it
   replaces, so a surviving mutant means the assertions are decorative.

   Never run the mutation arm in parallel: it mutates global var roots."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-elm.calc.ids :as ids]
            [hive-shape-elm.calc.lines :as lines]
            [hive-shape-elm.policy.kind :as kind]
            [hive-shape-elm.vocab :as vocab]
            [hive-test.trifecta :refer [deftrifecta]]))

(def gen-line
  (gen/elements ["" "    " "module M exposing (..)" "import Dict"
                 "f : Int" "f =" "    1" "-- a comment"]))

(def gen-source
  (gen/fmap #(str/join "\n" %) (gen/vector gen-line 0 10)))

(def gen-name (gen/fmap #(str "n" %) (gen/choose 0 5)))

(def gen-decl
  (gen/fmap (fn [[m n]] {:id (ids/mint m n)})
            (gen/tuple (gen/elements ["Store" "Store.Null" "Main"]) gen-name)))

;; =============================================================================
;; Golden + mutation
;; =============================================================================

(deftrifecta slice-trifecta hive-shape-elm.calc.lines/slice
  {:golden-path "test/golden/edn/lines-slice.edn"
   :apply? true
   :cases {:middle ["a\nb\nc\nd" 2 3]
           :whole ["a\nb\nc" 1 3]
           :single ["a\nb\nc" 2 2]
           :past-end ["a\nb" 1 99]
           :before-start ["a\nb" 0 0]
           :inverted ["a\nb\nc" 3 1]
           :empty-source ["" 1 1]}
   :gen (gen/tuple gen-source (gen/choose -1 6) (gen/choose -1 12))
   :num-tests 150
   :mutations [["always-empty" (fn [_ _ _] "")]
               ["drops-the-last-line"
                (fn [s a b]
                  (let [ls (vec (str/split (str s) #"\n" -1))
                        lo (max 0 (dec a))]
                    (str/join "\n" (subvec ls lo (max lo (min (count ls) (dec b)))))))]
               ["off-by-one-start"
                (fn [s a b]
                  (let [ls (vec (str/split (str s) #"\n" -1))
                        lo (max 0 a)]
                    (str/join "\n" (subvec ls lo (min (count ls) (max lo b))))))]]})

(deftrifecta with-separator-trifecta hive-shape-elm.calc.lines/with-separator
  {:golden-path "test/golden/edn/lines-with-separator.edn"
   :apply? true
   :cases {:two-blank-after ["a\n\n\nb" 1 1]
           :one-blank-after ["a\n\nb" 1 1]
           :none-after ["a\nb" 1 1]
           :blank-before-only ["a\n\n\nb" 4 4]
           :single-line ["a" 1 1]}
   :gen (gen/tuple gen-source (gen/choose 1 5) (gen/choose 1 5))
   :num-tests 150
   :mutations [["never-widens" (fn [_ a b] [a b])]
               ["always-widens-one" (fn [_ a b] [a (inc b)])]
               ["widens-backward-first"
                (fn [s a b] (if (lines/blank-line? s (dec a)) [(dec a) b] [a b]))]]})

(deftrifecta mint-trifecta hive-shape-elm.calc.ids/mint
  {:golden-path "test/golden/edn/ids-mint.edn"
   :apply? true
   :cases {:plain ["Store" "save"]
           :nested-module ["Store.Null" "save"]
           :type ["Store" "Store"]
           :blank-module ["" "save"]}
   :gen (gen/tuple (gen/elements ["Store" "Store.Null" ""]) gen-name)
   :num-tests 150
   :mutations [["drops-the-module" (fn [_ n] n)]
               ["separator-swap" (fn [m n] (str m "." n))]
               ["always-constant" (fn [_ _] "x/y")]]})

(deftrifecta module-of-path-trifecta hive-shape-elm.calc.ids/module-of-path
  {:golden-path "test/golden/edn/ids-module-of-path.edn"
   :apply? true
   :cases {:top ["src/Store.elm" ["src"]]
           :nested ["src/Store/Null.elm" ["src"]]
           :other-source-dir ["lib/Store.elm" ["lib" "src"]]
           :no-source-dir ["Store.elm" ["src"]]
           :dot-prefixed ["src/Store.elm" ["./src"]]}
   :gen (gen/tuple (gen/elements ["src/A.elm" "src/A/B.elm" "lib/C.elm" "D.elm"])
                   (gen/elements [["src"] ["lib" "src"] ["."]]))
   :num-tests 150
   :mutations [["keeps-the-source-dir" (fn [p _] (str/replace (str/replace p #"\.elm$" "") "/" "."))]
               ["keeps-the-extension" (fn [p _] (str/replace p "/" "."))]
               ["always-main" (fn [_ _] "Main")]]})

(deftrifecta tag->kind-trifecta hive-shape-elm.policy.kind/tag->kind
  {:golden-path "test/golden/edn/kind-tag.edn"
   :cases {:function "function"
           :type-alias "typeAlias"
           :custom-type "typedecl"
           :port "port"
           :infix "infix"
           :destructuring "destructuring"
           :nonsense "expression"}
   :gen (gen/elements (vec vocab/declaration-tags))
   :num-tests 150
   :mutations [["always-unknown" (fn [_] :elm/unknown)]
               ["everything-is-a-fn" (fn [_] :elm/fn)]
               ["nil-for-port" (fn [t] (when-not (= "port" t) (kind/tag->kind t)))]]})

;; =============================================================================
;; Laws
;; =============================================================================

(defspec slice-is-a-substring-of-its-source 200
  (prop/for-all [s gen-source a (gen/choose -1 8) b (gen/choose -1 12)]
    (str/includes? s (lines/slice s a b))))

(defspec splicing-a-slice-back-is-identity 200
  (prop/for-all [s gen-source a (gen/choose 1 6) b (gen/choose 1 6)]
    (let [a' (min a b), b' (max a b)]
      (or (not (lines/contains-extent? s a' b'))
          (= s (lines/splice s a' b' (lines/slice s a' b')))))))

(defspec with-separator-never-narrows 200
  (prop/for-all [s gen-source a (gen/choose 1 6) b (gen/choose 1 6)]
    (let [a' (min a b), b' (max a b)
          [x y] (lines/with-separator s a' b')]
      (and (<= x a') (>= y b')))))

(defspec uniquify-always-produces-unique-ids 200
  (prop/for-all [ds (gen/vector gen-decl 0 12)]
    (ids/unique? (ids/uniquify ds))))

(defspec mint-and-parse-are-inverse 200
  (prop/for-all [m (gen/elements ["Store" "Store.Null" "Main"]) n gen-name]
    (= {:module m :name n} (ids/parse (ids/mint m n)))))

(defspec tag->kind-is-total 200
  (prop/for-all [t (gen/one-of [(gen/elements (vec vocab/all-tags))
                                (gen/fmap str gen/string-alphanumeric)])]
    (keyword? (kind/tag->kind t))))

;; =============================================================================
;; The coverage gate
;; =============================================================================

(deftest every-declaration-form-is-reachable
  (testing "the universe comes from elm-syntax's own type declarations"
    (is (seq vocab/declaration-constructors)
        "a vacuous universe would make the next assertions pass for any table")
    (is (= 6 (count vocab/declaration-constructors))
        "elm-syntax 7.3.9 declares six Declaration constructors")
    (is (empty? vocab/uncovered-constructors)
        (str "elm-syntax grew a declaration form this tier cannot see: "
             vocab/uncovered-constructors))
    (is (empty? kind/unmapped)
        (str "a tag with no kind: " kind/unmapped))))

(deftest the-vocabulary-is-derived-and-says-where-from
  (is (str/includes? (str (:source vocab/derived)) "Elm/Syntax"))
  (is (= "stil4m/elm-syntax 7.3.9" (:package vocab/derived)))
  (is (= 10 (:types vocab/derived)))
  (is (= 67 (:tags vocab/derived))))

(deftest elm-needs-no-container-segment
  (testing "the Rust counterexample bites one level up, at the module"
    (is (not= (ids/mint "Store" "save") (ids/mint "Store.Null" "save"))
        "`save` is declared in both modules of the golden project")))
