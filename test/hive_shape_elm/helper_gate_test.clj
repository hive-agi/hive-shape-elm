(ns hive-shape-elm.helper-gate-test
  "The committed helper must match the Elm source it claims to be built from.

   `resources/elmast/elmast.js` is a BUILD ARTIFACT that ships in the jar. An
   edit to `Main.elm` that is never rebuilt leaves the tier running the old
   helper, and nothing else in the suite would notice: every test would keep
   passing against stale behaviour.

   The gate is a DIGEST written by `dev/build-helper.sh`, not a rebuild, so it
   runs everywhere. A rebuild-and-compare gate would need elm, network access
   and an elm-stuff cache, which means it would be skipped on exactly the
   machines where drift is most likely."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import [java.security MessageDigest]))

(defn sha256
  "Hex SHA-256 of a string."
  [s]
  (->> (.digest (MessageDigest/getInstance "SHA-256") (.getBytes ^String s "UTF-8"))
       (map #(format "%02x" %))
       (apply str)))

(deftest the-committed-helper-matches-its-elm-source
  (let [src (io/resource "elmast/src/Main.elm")
        stamp (io/resource "elmast/elmast.js.sha256")
        js (io/resource "elmast/elmast.js")]
    (testing "all three artifacts ship"
      (is (some? src) "the Elm source must ship, so the .js is reproducible")
      (is (some? js) "the compiled helper must ship, so node alone can run it")
      (is (some? stamp) "the digest must ship, or this gate is vacuous"))
    (when (and src stamp)
      (is (= (str/trim (slurp stamp)) (sha256 (slurp src)))
          (str "resources/elmast/src/Main.elm has changed since elmast.js was "
               "built. Run dev/build-helper.sh.")))))

(deftest the-helper-is-the-thing-it-claims-to-be
  (testing "a stale or empty artifact would pass a digest check it never reached"
    (let [js (slurp (io/resource "elmast/elmast.js"))]
      (is (< 100000 (count js))
          "the compiled Elm runtime is hundreds of kilobytes; a stub is not it")
      (is (str/includes? js "Elm.Main")
          "the artifact must expose the module run.js initialises"))))
