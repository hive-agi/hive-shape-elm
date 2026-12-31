(ns hive-shape-elm.evidence-test
  "The Elm tier's evidence entries, held to hive-shape's judgement.

   The CALCULATION is exercised over elm-syntax nodes built by hand, in the
   shape `Elm.Syntax.File.encode` produces, so nothing there needs the AST
   helper. The ENTRIES, which reach the helper to reattach a detached
   signature, are measured only when it answers, and say so when it does
   not."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.calc.evidence :as calc]
            [hive-shape-elm.descriptor :as d]
            [hive-shape-elm.evidence :as ev]
            [hive-shape-elm.parse :as parse]
            [hive-shape.lang.evidence :as evidence]))

;; =============================================================================
;; Nodes, in elm-syntax's own encoding
;; =============================================================================

(defn- node [v] {:range [1 1 1 1] :value v})

(defn- typed [name & args]
  (node {:type "typed"
         :typed {:moduleNameAndName (node {:moduleName [] :name name})
                 :args (vec args)}}))

(defn- arrow [l r] (node {:type "function" :function {:left l :right r}}))

(defn- generic [v] (node {:type "generic" :generic {:value v}}))

(deftest type-schema-over-hand-built-annotations
  (is (= [:int []] (calc/type-schema (typed "Int"))))
  (is (= [:boolean []] (calc/type-schema (typed "Bool"))))
  (is (= [[:vector :int] []] (calc/type-schema (typed "List" (typed "Int")))))
  (is (= [[:maybe :string] []] (calc/type-schema (typed "Maybe" (typed "String")))))
  (is (= [:any ["Char"]] (calc/type-schema (typed "Char"))))
  (is (= [:any ["a"]] (calc/type-schema (generic "a"))))
  (is (= [[:vector :any] ["Order"]] (calc/type-schema (typed "List" (typed "Order"))))
      "a container keeps its head and carries the element's loss up"))

(deftest the-annotation-spine-uncurries
  (let [ann (arrow (typed "Int") (arrow (typed "Int") (typed "Bool")))
        [params ret] (calc/annotation-spine ann)]
    (is (= 2 (count params)))
    (is (= [:boolean []] (calc/type-schema ret)))))

(defn- var-arg [n] (node {:type "var" :var {:value n}}))

(defn- fn-node
  "A `function` declaration node: `sig-ann` nil means unannotated, and
   `args` may be pre-built argument nodes or plain names."
  [name sig-ann args expr]
  (node {:type "function"
         :function {:signature (when sig-ann
                                 (node {:name (node name) :typeAnnotation sig-ann}))
                    :declaration (node {:name (node name)
                                        :arguments (mapv #(if (string? %) (var-arg %) %) args)
                                        :expression expr})}}))

(defn- var-ref [n]
  (node {:type "functionOrValue" :functionOrValue {:moduleName [] :name n}}))

(defn- op [o l r]
  (node {:type "operatorapplication" :operatorapplication {:operator o :left l :right r}}))

(defn- int-lit [n] (node {:type "integer" :integer n}))

(defn- if-block [c a b] (node {:type "ifBlock" :ifBlock {:clause c :then a :else b}}))

(defn- app [& nodes] (node {:type "application" :application (vec nodes)}))

(def ^:private add-node
  (fn-node "add"
           (arrow (typed "Int") (arrow (typed "Int") (typed "Int")))
           ["a" "b"]
           (op "+" (var-ref "a") (var-ref "b"))))

(defn- body-of [n] (:body (calc/lowering-of n)))
(defn- construct-of [n] (:construct (calc/lowering-of n)))

(deftest contract-and-lowering-over-hand-built-nodes
  (is (= {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2}
         (calc/contract-of add-node)))
  (is (= {:name 'add :params '[a b] :body '(+ a b)}
         (calc/lowering-of add-node)))
  (testing "an unannotated function has no contract"
    (is (nil? (calc/contract-of (fn-node "f" nil ["a"] (var-ref "a")))))))

(deftest the-fragment
  (let [a (var-ref "a") b (var-ref "b") n (var-ref "n")]
    (is (= '(if (< a b) a b)
           (body-of (fn-node "min" nil ["a" "b"] (if-block (op "<" a b) a b)))))
    (is (= '(quot a 2)
           (body-of (fn-node "h" nil ["a"] (op "//" a (int-lit 2))))))
    (is (= '(rem n 2)
           (body-of (fn-node "e" nil ["n"] (app (var-ref "modBy") (int-lit 2) n))))
        "modBy spells the divisor first; rem takes it second")
    (is (= '(fact (- n 1))
           (body-of (fn-node "fact" nil ["n"] (app (var-ref "fact") (op "-" n (int-lit 1)))))))))

(deftest refusals-are-named
  (let [s (var-ref "s") a (var-ref "a") b (var-ref "b")
        pattern-arg (node {:type "tuple" :tuple []})]
    (is (= "++" (construct-of (fn-node "g" nil ["s"] (op "++" s s)))))
    (is (= "helper" (construct-of (fn-node "g" nil ["s"] (app (var-ref "helper") s)))))
    (is (= "pattern-argument" (construct-of (fn-node "g" nil [pattern-arg] (int-lit 1)))))
    (is (= '(!= a b) (body-of (fn-node "d" nil ["a" "b"] (op "/=" a b))))
        "inequality lowers faithfully; the kernel refuses it")))

;; =============================================================================
;; The entries, through the AST helper when it answers
;; =============================================================================

(def ^:private add-src "add : Int -> Int -> Int\nadd a b =\n    a + b")
(def ^:private greet-src "greet : String -> String\ngreet name =\n    \"hi \" ++ name")

(deftest ^:toolchain the-entries-reattach-a-detached-signature
  (if-not (parse/available?)
    (println "SKIP: the elm-syntax helper is unavailable; the entries were not measured")
    (let [add {:tag "function" :name "add" :src add-src}
          greet {:tag "function" :name "greet" :src greet-src}]
      (is (= {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2} (ev/contract add)))
      (is (= {:name 'add :params '[a b] :body '(+ a b)} (ev/lower add)))
      (is (= '[(malli.core/=> add [:=> [:cat :int :int] :int])
               (ansatz.core/defn add [a b] (+ a b))]
             (:forms (evidence/lift d/descriptor add))))
      (is (= [:unsupported-construct] (:reasons (evidence/provable d/descriptor greet))))
      (is (nil? (ev/contract {:tag "typeAlias" :name "T" :src "type alias T = Int"}))))))
