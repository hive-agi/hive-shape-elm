(ns hive-shape-elm.form-test
  "Declarations as form data: the promote/render pair.

   `render-parts` is pure and carries golden + property + mutation. The
   round trip through the elm-syntax helper needs node only; the layout check
   needs elm-format and is guarded on it separately."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape-elm.calc.form :as form]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.render :as render]
            [hive-shape-elm.schema :as schema]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn ast? [] (parse/available?))
(defn fmt? [] (elmformat/available?))

;; =============================================================================
;; Generators: parts in elm-format's own layout
;; =============================================================================

(def gen-lower (gen/elements ["alpha" "beta" "count" "size" "go"]))
(def gen-upper (gen/elements ["Store" "Outcome" "Item" "Msg" "Model"]))
(def gen-type (gen/elements ["Int" "String" "Bool" "List Int" "Maybe String"
                             "Int -> Int" "{ a : Int, b : String }"]))
(def gen-doc
  "elm-format writes a doc comment's closer on its own line."
  (gen/elements [nil "{-| A doc.\n-}" "{-| Two\nlines.\n-}"]))
(def gen-body (gen/elements ["1" "x" "x + 1" "\"text\"" "[ 1, 2 ]"
                             "case x of\n    _ ->\n        0"
                             "let\n    y =\n        2\nin\ny"]))

(defn- with-doc [m doc] (cond-> m doc (assoc :documentation doc)))

(def gen-fn
  (gen/fmap (fn [[nm sig? doc body]]
              (with-doc (cond-> {:kind :elm/fn :name nm :arguments ["x"] :body body}
                          sig? (assoc :signature "Int -> Int"))
                doc))
            (gen/tuple gen-lower gen/boolean gen-doc gen-body)))

(def gen-alias
  (gen/fmap (fn [[nm gs t doc]]
              (with-doc {:kind :elm/type-alias :name nm :generics gs :type-annotation t} doc))
            (gen/tuple gen-upper (gen/elements [[] ["a"] ["a" "b"]]) gen-type gen-doc)))

(def gen-constructor
  (gen/fmap (fn [[nm args]] {:name nm :arguments args})
            (gen/tuple gen-upper
                       (gen/vector (gen/elements ["Int" "String" "(List Int)"
                                                  "{ x : Int\n, y : Int\n}"])
                                   0 2))))

(def gen-custom
  (gen/fmap (fn [[nm cs doc]]
              (with-doc {:kind :elm/custom-type :name nm :generics []
                         :constructors (vec (vals (into {} (map (juxt :name identity)) cs)))}
                doc))
            (gen/tuple gen-upper (gen/vector gen-constructor 1 3) gen-doc)))

(def gen-port
  (gen/fmap (fn [[nm t]] {:kind :elm/port :name nm :type-annotation t})
            (gen/tuple gen-lower (gen/elements ["String -> Cmd msg" "(Int -> msg) -> Sub msg"]))))

(def gen-form (gen/one-of [gen-fn gen-alias gen-custom gen-port]))

(def header
  "A module header. The import keeps a leading doc comment on the first
   declaration rather than on the module."
  "port module Gen exposing (..)\n\nimport Basics\n\n\n")

(defn- promoted
  "The single declaration `text` parses to, under a module header."
  [text]
  (first (:decls (parse/parse (str header text "\n")))))

(defn- parts
  "The kind, name and parts of `d`, an empty vector counting as absent."
  [d]
  (into {} (remove (fn [[_ v]] (and (vector? v) (empty? v))))
        (select-keys d (cons :kind (cons :name form/part-keys)))))

;; =============================================================================
;; Golden + property + mutation over render-parts
;; =============================================================================

(deftrifecta render-parts-trifecta hive-shape-elm.calc.form/render-parts
  {:golden-path "test/golden/edn/form-render-parts.edn"
   :cases {:fn {:kind :elm/fn :name "add" :signature "Int -> Int -> Int"
                :arguments ["a" "b"] :body "a + b"}
           :fn-no-signature {:kind :elm/fn :name "zero" :arguments [] :body "0"}
           :fn-documented {:kind :elm/fn :name "f" :documentation "{-| Doc.\n-}"
                           :arguments [] :body "let\n    y =\n        2\nin\ny"}
           :fn-multi-line-signature {:kind :elm/fn :name "g" :arguments ["r"] :body "r.a"
                                     :signature "{ a : Int\n, b : Int\n}\n-> Int"}
           :alias {:kind :elm/type-alias :name "Pair" :generics ["a"]
                   :type-annotation "( a, a )"}
           :custom {:kind :elm/custom-type :name "T" :generics []
                    :constructors [{:name "A" :arguments []}
                                   {:name "B" :arguments ["Int" "{ x : Int\n, y : Int\n}"]}]}
           :port {:kind :elm/port :name "send" :type-annotation "String -> Cmd msg"}
           :missing-body {:kind :elm/fn :name "f"}
           :unmodelled {:kind :elm/infix :name "+"}}
   :gen gen-form
   :pred string?
   :num-tests 100
   :mutations [["always-nil" (fn [_] nil)]
               ["drops-the-documentation"
                (fn [n] (form/render-parts (dissoc n :documentation)))]
               ["two-space-body"
                (fn [n] (some-> (form/render-parts n) (str/replace "\n    " "\n  ")))]
               ["one-blank-line-short"
                (fn [n] (some-> (form/render-parts n) (str/replace #"\n\s+\| " "\n| ")))]]})

(defspec every-generated-form-is-a-node 100
  (prop/for-all [f gen-form]
    (schema/node? f)))

(defspec render-goes-through-the-parts-when-there-is-no-src 100
  (prop/for-all [f gen-form]
    (= (form/render-parts f) (render/render f))))

(defspec a-structured-false-node-renders-its-src 100
  (prop/for-all [f gen-form]
    (= "SRC" (render/render (assoc f :structured? false :src "SRC")))))

;; =============================================================================
;; The pair: promote . render is the identity on parts
;; =============================================================================

(defspec ^:toolchain promote-of-render-recovers-the-parts 60
  (prop/for-all [f gen-form]
    (or (not (ast?))
        (let [d (promoted (render/render f))]
          (and (:structured? d)
               (= (parts f) (parts d)))))))

(defspec ^:toolchain a-rendered-form-is-elm-format-clean 30
  (prop/for-all [f gen-form]
    (or (not (fmt?))
        (let [m (str header (render/render f) "\n")]
          (= m (:source (elmformat/format-source m)))))))

(deftest ^:toolchain structured-is-claimed-only-when-the-parts-render-the-source
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (do
      (testing "a comment between constructors is not a part, so it stays unstructured"
        (let [src (str header "type T\n    = -- first\n      A\n    | B\n")
              d (first (:decls (parse/parse src)))]
          (is (= :elm/custom-type (:kind d)))
          (is (false? (:structured? d)))
          (is (nil? (:constructors d)) "an unstructured node carries no parts")
          (is (= (:src d) (render/render d)))))
      (testing "each modelled kind promotes, and renders its source with :src removed"
        (let [src (str header
                       "{-| Doc.\n-}\nadd : Int -> Int -> Int\nadd a b =\n    a + b\n\n\n"
                       "type alias R =\n    { a : Int }\n\n\n"
                       "type T a\n    = A a\n    | B\n\n\n"
                       "port send : String -> Cmd msg\n")
              ds (remove :container (:decls (parse/parse src)))]
          (is (= [:elm/fn :elm/type-alias :elm/custom-type :elm/port] (mapv :kind ds)))
          (doseq [d ds]
            (is (:structured? d) (:name d))
            (is (= (:src d) (render/render (dissoc d :src))) (:name d))))))))

(deftest ^:toolchain the-golden-module-is-fully-structured
  (if-not (ast?)
    (is true "helper unavailable; not measured")
    (let [ds (for [f (file-seq (java.io.File. "test/golden/elmmod/src"))
                   :when (str/ends-with? (str f) ".elm")
                   d (remove :container (:decls (parse/parse (slurp f))))]
               d)]
      (is (seq ds) "a vacuous corpus would pass this trivially")
      (is (every? :structured? ds) (pr-str (mapv :id (remove :structured? ds))))
      (is (every? #(= (:src %) (render/render (dissoc % :src))) ds)))))
