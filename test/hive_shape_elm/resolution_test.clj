(ns hive-shape-elm.resolution-test
  "The rules of `calc.scope` and `calc.project` over plain data: no node, no
   elm, no file. Each lookup rule was first checked against `elm make` 0.19.3."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.edges :as edges]
            [hive-shape-elm.calc.project :as project]
            [hive-shape-elm.calc.scope :as scope]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.policy.kind]
            [hive-shape-elm.port :as port]
            [hive-shape-elm.resolve :as resolve]
            [hive-shape-elm.vocab :as vocab]))

(defn- module-interface
  "An interface of values `names`, each target naming its module."
  [m names]
  (reduce #(assoc-in %1 [:values %2] [m %2]) scope/empty-interface names))

(def modules
  {"A" (module-interface "A" ["f" "g"])
   "B" (module-interface "B" ["f" "h"])})

(defn- look [own imports site]
  (scope/lookup (scope/file-scope (module-interface "Me" own) imports modules)
                (merge {:space :value :qualifier ""} site)))

(def f-entry [{:space :value :name "f"}])

(deftest lookup-follows-elm
  (testing "own before imported, local before own"
    (is (= {:target ["Me" "f"]} (look ["f"] [{:module "A" :exposing :all}] {:name "f"})))
    (is (= {:local? true} (look ["f"] [] {:name "f" :local? true}))))
  (testing "two suppliers are ambiguous, also when one is explicit"
    (doseq [e [:all f-entry]]
      (is (= :ambiguous (:unresolved (look [] [{:module "A" :exposing e} {:module "B" :exposing :all}]
                                           {:name "f"}))))))
  (testing "an alias replaces the module's name, and may be shared"
    (let [is' [{:module "A" :alias "X"} {:module "B" :alias "X"}]]
      (is (= {:target ["A" "g"]} (look [] is' {:name "g" :qualifier "X"})))
      (is (= {:target ["B" "h"]} (look [] is' {:name "h" :qualifier "X"})))
      (is (= :ambiguous (:unresolved (look [] is' {:name "f" :qualifier "X"}))))
      (is (= {:unresolved :not-found} (look [] is' {:name "g" :qualifier "A"})))))
  (testing "the module's own name is no qualifier inside it"
    (is (= {:unresolved :not-found} (look ["f"] [] {:name "f" :qualifier "Me"}))))
  (testing "what was not read is said, never guessed"
    (is (= {:unresolved :unread-module :modules #{"Z"}}
           (look [] [{:module "Z" :exposing :all}] {:name "f"})))
    (is (= {:unresolved :unread-module :modules #{"Z"}}
           (look [] [{:module "Z" :exposing f-entry} {:module "A" :exposing nil}] {:name "f"})))
    (is (= {:target ["A" "f"] :unread #{"Z"}}
           (look [] [{:module "A" :exposing :all} {:module "Z" :exposing :all}] {:name "f"})))))

(def gen-import
  (gen/fmap (fn [[m a e]] (cond-> {:module m :exposing e} a (assoc :alias a)))
            (gen/tuple (gen/elements ["A" "B" "Z"]) (gen/elements [nil "X"])
                       (gen/elements [nil :all f-entry]))))

(defspec a-target-always-comes-from-the-module-itself-or-an-import 200
  (prop/for-all [own (gen/elements [[] ["f"] ["f" "g"]])
                 imports (gen/vector gen-import 0 4)
                 nm (gen/elements ["f" "g" "h" "nope"])
                 q (gen/elements ["" "A" "B" "X"])]
    (let [{:keys [target unresolved]} (look own imports {:name nm :qualifier q})]
      (if target
        (contains? (conj (into #{} (map :module) imports) "Me") (first target))
        (some? unresolved)))))

(deftest an-import-means-the-file-its-project-sees
  (let [files [{:rel "one/src/Util.elm" :module "Util"} {:rel "two/src/Util.elm" :module "Util"}
               {:rel "one/src/Main.elm" :module "Main"} {:rel "one/tests/T.elm" :module "T"}
               {:rel "loose/A.elm" :module "A"} {:rel "loose/B.elm" :module "B"}]
        app (fn [d] (project/project-of d {:type "application" :source-directories ["src"]}))
        go (fn [ps rel module target]
             (project/resolve-module (project/module-table files) ps {:rel rel :module module} target))
        ps [(app "one") (app "two")]]
    (is (= {:file "one/src/Util.elm" :confidence 1.0} (go ps "one/src/Main.elm" "Main" "Util")))
    (is (= {:file "one/src/Util.elm" :confidence 1.0} (go ps "one/tests/T.elm" "T" "Util"))
        "elm-test compiles tests/ beside the source directories")
    (is (= {:file "loose/B.elm" :confidence 0.9} (go ps "loose/A.elm" "A" "B")))
    (is (= {:file "one/src/Main.elm" :confidence 0.5} (go ps "loose/A.elm" "A" "Main")))
    (is (= {:several ["one/src/Util.elm" "two/src/Util.elm"]} (go ps "loose/A.elm" "A" "Util")))
    (is (nil? (go ps "one/src/Main.elm" "Main" "A")) "another project's file is not in reach")))

(deftest package-versions
  (is (= "1.10.0" (project/pick-version "1.0.0 <= v < 2.0.0" ["1.9.0" "1.10.0" "2.0.0"])))
  (is (= "1.0.5" (project/pick-version "1.0.5" ["1.0.4" "1.0.5" "1.0.6"])))
  (is (nil? (project/pick-version "3.0.0 <= v < 4.0.0" ["1.0.5"])))
  (is (nil? (project/normalise "a" "../../b")) "a source directory above the root is not in it"))

(deftest every-declaration-tag-has-a-label
  (is (= (set vocab/declaration-tags) (set (keys edges/tag->label)))))

(deftest ^:toolchain an-import-edit-sees-operators-and-not-locals
  (if-not (parse/available?)
    (is true "helper unavailable; not measured")
    (let [refs (resolve/referenced-qualified
                (port/ast-of elmast/host
                             "module M exposing (..)\n\n\nf size =\n    P.a |= size\n"))]
      (is (= #{["P" "a"] ["" "|="]} refs)))))
