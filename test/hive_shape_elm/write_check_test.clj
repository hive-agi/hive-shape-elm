;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.write-check-test
  "check-module's write-check mode: one file compiled in the project its
   nearest elm.json names, bounded, answered with structured problems.

   The pure adapter and the elm-absent, no-elm.json and timeout answers need
   no toolchain. The compile cases need a real elm whose package cache holds
   elm/core and elm/json, and are skipped by name when it does not."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmmake :as elmmake]
            [hive-shape-elm.compile-report :as report]
            [hive-shape-elm.edit :as edit]))

(defn- tmp-dir []
  (str (java.nio.file.Files/createTempDirectory
        "elm-write-check" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- elm-version
  "The version the elm a write check would run reports, or nil when it
   cannot run. Binding `elmmake/*command*` to a missing path makes elm
   absent for this whole suite."
  []
  (try (let [{:keys [exit out]} (sh/sh (or (not-empty (str elmmake/*command*)) "elm") "--version")]
         (when (zero? exit) (str/trim out)))
       (catch Exception _ nil)))

(defn- cached? [version pkg]
  (.isDirectory (io/file (System/getProperty "user.home") ".elm" version "packages" "elm" pkg)))

(defn- compile-ready
  "The elm version when elm runs and its package cache holds elm/core 1.0.5
   and elm/json 1.1.3 (no network needed); else nil."
  []
  (when-let [v (elm-version)]
    (when (and (cached? v "core/1.0.5") (cached? v "json/1.1.3")) v)))

(defn- project! [version]
  (let [d (tmp-dir)]
    (.mkdirs (io/file d "src"))
    (spit (io/file d "elm.json")
          (str "{\"type\": \"application\", \"source-directories\": [\"src\"],"
               " \"elm-version\": \"" version "\","
               " \"dependencies\": {\"direct\": {\"elm/core\": \"1.0.5\", \"elm/json\": \"1.1.3\"},"
               " \"indirect\": {}},"
               " \"test-dependencies\": {\"direct\": {}, \"indirect\": {}}}"))
    d))

(def good "module Main exposing (size)\n\n\nsize : Int\nsize =\n    1\n")
(def bad "module Main exposing (size)\n\n\nsize : Int\nsize =\n    \"x\"\n")

;; =============================================================================
;; Pure adapter
;; =============================================================================

(deftest the-adapter-projects-hive-elm-problems
  (let [report-of (fn [_root _result]
                    {:report/state :failed
                     :report/problems [{:problem/title "TYPE MISMATCH" :problem/path "/p/src/Main.elm"
                                        :problem/line 6 :problem/column 5 :problem/message "m"}
                                       {:problem/title "BAD JSON" :problem/path "elm.json"
                                        :problem/line nil :problem/column nil :problem/message "j"}]})
        a (report/answer "/p" report-of {:exit 1 :out "" :err "{}"})]
    (is (false? (:ok a)))
    (is (= :hive-elm (:parser a)))
    (is (= [{:file "/p/src/Main.elm" :line 6 :column 5 :title "TYPE MISMATCH" :message "m"}
            {:file "/p/elm.json" :line nil :column nil :title "BAD JSON" :message "j"}]
           (:problems a)))
    (is (= [{:gate "make" :ok false}] (:runs a)))))

(deftest without-hive-elm-the-text-is-one-problem
  (let [a (report/answer "/p" nil {:exit 1 :out "" :err "-- SOMETHING --\nbroken"})]
    (is (= :text (:parser a)))
    (is (= [{:file nil :line nil :column nil :title "BUILD FAILED" :message "-- SOMETHING --\nbroken"}]
           (:problems a)))
    (is (= "-- SOMETHING --\nbroken" (:output (first (:runs a)))))))

(deftest a-clean-exit-is-ok-with-no-problems
  (is (= {:ok true :runs [{:gate "make" :ok true}] :problems [] :root "/p" :parser :text}
         (report/answer "/p" nil {:exit 0 :out "" :err ""}))))

;; =============================================================================
;; Boundary, no toolchain needed
;; =============================================================================

(deftest the-project-root-is-the-nearest-elm-json
  (let [outer (tmp-dir)
        inner (io/file outer "apps" "one")]
    (.mkdirs (io/file inner "src" "Deep"))
    (spit (io/file outer "elm.json") "{}")
    (spit (io/file inner "elm.json") "{}")
    (is (= (.getPath inner) (elmmake/project-root (str inner "/src/Deep/X.elm")))
        "a nested project wins over the outer one")
    (is (= outer (elmmake/project-root (str outer "/src/Y.elm"))))
    (is (nil? (elmmake/project-root "/nonexistent-root-xyz/src/Z.elm")))))

(deftest no-elm-json-is-named
  (let [d (tmp-dir)
        f (str d "/src/Main.elm")]
    (.mkdirs (io/file d "src"))
    (spit f good)
    (when-not (elmmake/project-root f)
      (is (= :elm-json-absent (:reason (edit/check-module nil [f] {:write-check? true})))))))

(deftest an-absent-elm-is-named
  (let [d (tmp-dir) f (str d "/src/Main.elm")]
    (.mkdirs (io/file d "src"))
    (spit (io/file d "elm.json") "{}")
    (spit f good)
    (binding [elmmake/*command* "/nonexistent/elm"]
      (let [a (edit/check-module nil [f] {:write-check? true})]
        (is (= :elm-absent (:reason a)))
        (is (= d (:root a)))))))

(deftest a-compile-that-does-not-finish-is-bounded
  (let [d (tmp-dir) f (str d "/src/Main.elm")
        slow (io/file d "slow-elm")]
    (.mkdirs (io/file d "src"))
    (spit (io/file d "elm.json") "{}")
    (spit f good)
    (spit slow "#!/bin/sh\nsleep 30\n")
    (.setExecutable slow true)
    (binding [elmmake/*command* (.getPath slow)]
      (let [t0 (System/currentTimeMillis)
            a  (edit/check-module nil [f] {:write-check? true :timeout-ms 300})]
        (is (= :timeout (:reason a)))
        (is (< (- (System/currentTimeMillis) t0) 5000))))))

;; =============================================================================
;; Real elm
;; =============================================================================

(deftest a-type-error-is-located-and-its-fix-is-clean
  (if-let [v (compile-ready)]
    (let [d (project! v) f (str d "/src/Main.elm")]
      (spit f bad)
      (let [a (edit/check-module nil [f] {:write-check? true})
            p (first (:problems a))]
        (is (false? (:ok a)) (pr-str a))
        (if (= :hive-elm (:parser a))
          (is (= [f 6 5 "TYPE MISMATCH"] [(:file p) (:line p) (:column p) (:title p)]))
          (is (str/includes? (:message p) "TYPE MISMATCH") "hive-elm absent: the text is kept")))
      (spit f good)
      (is (= {:ok true :problems []} (select-keys (edit/check-module nil [f] {:write-check? true})
                                                  [:ok :problems]))))
    (is true "elm or its elm/core + elm/json package cache absent; compile not measured")))

(defn- copy-golden!
  "A fresh copy of test/golden/`name` (elm-stuff excluded), as its path.
   Located through the classpath, since test/ is on it."
  [name]
  (let [src (.getParentFile (io/file (io/resource (str "golden/" name "/elm.json"))))
        d   (tmp-dir)]
    (doseq [^java.io.File f (file-seq src)
            :when (and (.isFile f) (not (str/includes? (str f) "/elm-stuff/")))]
      (let [rel (str (.relativize (.toPath src) (.toPath f)))
            out (io/file d rel)]
        (.mkdirs (.getParentFile out))
        (io/copy f out)))
    d))

(defn- store-size-returns-string!
  "Store.size becomes `Store -> String`; Store.elm itself still type-checks."
  [d]
  (let [f (io/file d "src" "Store.elm")]
    (spit f (-> (slurp f)
                (str/replace "size : Store -> Int\nsize s =\n    List.length s"
                             "size : Store -> String\nsize s =\n    String.fromInt (List.length s)")
                (str/replace "twice s =\n    size s + size s"
                             "twice s =\n    List.length s + List.length s")))
    (str f)))

(deftest a-change-that-breaks-a-dependent-is-reported-in-the-dependent
  (if (= "0.19.3" (compile-ready))
    (let [d (copy-golden! "elmrename")
          f (store-size-returns-string! d)
          a (edit/check-module nil [f] {:write-check? true})]
      (is (false? (:ok a)) "Store.elm compiles alone, but Main.elm, which imports it, does not")
      (if (= :hive-elm (:parser a))
        (is (some #(= (str d "/src/Main.elm") (:file %)) (:problems a)) (pr-str (:problems a)))
        (is (str/includes? (:message (first (:problems a))) "/src/Main.elm") "hive-elm absent: the text is kept"))
      (is (not-any? #(= f (:file %)) (:problems a)) "the edited file itself is clean"))
    (is true "elm 0.19.3 with elm/core + elm/json cached absent; not measured")))

(deftest an-unrelated-module-failing-already-is-reported-with-its-own-file
  (if-let [v (compile-ready)]
    (let [d (project! v)
          f (str d "/src/Main.elm")
          other (str d "/src/Other.elm")]
      (spit f good)
      (spit other "module Other exposing (x)\n\n\nx : Int\nx =\n    \"no\"\n")
      (let [a (edit/check-module nil [f] {:write-check? true})]
        (is (false? (:ok a)))
        (if-not (= :hive-elm (:parser a))
          (is (str/includes? (:message (first (:problems a))) other) "hive-elm absent: the text is kept")
          (is (= [["TYPE MISMATCH" other 6]]
                 (mapv (juxt :title :file :line) (:problems a)))))))
    (is true "elm or its package cache absent; not measured")))

(deftest a-broken-elm-json-is-named
  (if-let [_ (elm-version)]
    (let [d (tmp-dir) f (str d "/src/Main.elm")]
      (.mkdirs (io/file d "src"))
      (spit f good)
      (spit (io/file d "elm.json") "{ \"type\": \"application\", ")
      (let [a (edit/check-module nil [f] {:write-check? true})]
        (is (false? (:ok a)))
        (is (seq (:problems a)))
        (when (= :hive-elm (:parser a))
          (is (= (str d "/elm.json") (:file (first (:problems a))))))))
    (is true "elm absent; not measured")))
