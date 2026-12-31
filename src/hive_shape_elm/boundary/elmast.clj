;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.boundary.elmast
  "The elm-syntax host: an `IAstSource` backed by a compiled Elm program run
   under node.

   The helper is `resources/elmast/elmast.js`, COMMITTED, because it is
   portable JavaScript compiled from `resources/elmast/src/Main.elm` and not a
   host-specific binary. So the runtime dependency is `node` alone; `elm` is
   needed only to regenerate it, which `dev/build-helper.sh` does and a
   ^:toolchain test checks.

   Every entry answers a VALUE: a missing node, a helper that dies and
   unreadable output are all `{:error ...}` maps."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-elm.port :as port]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file Files Path Paths]
           [java.nio.file.attribute FileAttribute]))

(def ^:const helper-resources
  ["elmast/elmast.js" "elmast/run.js"])

(defn- cache-dir ^Path []
  (Paths/get (System/getProperty "user.home")
             (into-array String [".cache" "hive-shape-elm"])))

(defn- helper-texts
  "The `helper-resources` texts, in order, or nil when any is missing from the
   jar. The values that key the staging cache and are written into it."
  []
  (let [ts (mapv #(some-> (io/resource %) slurp) helper-resources)]
    (when (every? some? ts) ts)))

(defn- cache-key
  "The staging directory's name: the helper's own bytes AND the node banner
   that will run it, so a helper regenerated from a newer `Main.elm` or a
   moved node keys to a FRESH directory rather than being served the previous
   unpack. The committed `elmast.js` is a build artifact; a source-only or
   presence-only key cannot see it change.

   Pure in its arguments, so the keying is testable without a cache on disk."
  [texts node-banner]
  (toolchain/helper-key texts node-banner {:length 12}))

(defn node-present?
  "True iff `node` can run. Never throws."
  []
  (try (zero? (:exit (sh/sh "node" "--version")))
       (catch java.io.IOException _ false)
       (catch Exception _ false)))

(defn- staged
  "Unpack the helper resources into a cache keyed by `cache-key` and answer the
   runner's path, or an `{:error ...}` map when a resource is missing.

   Staged rather than run from the classpath because the resources may live
   inside a jar, and node cannot require a path inside one. Keyed rather than
   flat because the resources are a BUILD ARTIFACT: a stale copy from a
   previous unpack must not be served after the committed helper is rebuilt or
   node moves."
  []
  (if-let [texts (helper-texts)]
    (let [dir (.resolve (cache-dir)
                        (cache-key texts (toolchain/version-of "node" "--version")))
          runner (.resolve dir "run.js")]
      (if (Files/isReadable runner)
        (str runner)
        (try
          (Files/createDirectories dir (make-array FileAttribute 0))
          (doseq [[r text] (map vector helper-resources texts)]
            (spit (.toFile (.resolve dir (last (str/split r #"/")))) text))
          (str runner)
          (catch Exception e
            {:error :elmast/no-helper-source :reason (ex-message e)}))))
    {:error :elmast/no-helper-source
     :reason "a helper resource is missing from the jar"}))

(def ^:private cached-runner (memoize staged))

(defn- run
  "Run the helper over `source` and read its answer. Total."
  [source]
  (if-not (node-present?)
    {:error :elmast/no-toolchain
     :reason "node is not on PATH, so the elm-syntax tree cannot be read"}
    (let [r (cached-runner)]
      (if (map? r)
        r
        (let [dir (Files/createTempDirectory "hive-shape-elm" (make-array FileAttribute 0))
              f (.resolve dir "Snippet.elm")]
          (try
            (spit (.toFile f) source)
            (let [{:keys [exit out err]} (sh/sh "node" r (str f))]
              (cond
                (and (not (zero? exit)) (str/blank? out))
                {:error :elmast/helper-failed
                 :reason (str "exit " exit ": " (str/trim (or err "")))}

                (str/blank? out)
                {:error :elmast/empty-answer
                 :reason "the helper exited without writing an answer"}

                :else
                (try
                  (let [a (json/read-str out :key-fn keyword)]
                    (if-let [e (:error a)]
                      {:error :elmast/parse-failed :reason e}
                      (:ok a)))
                  (catch Exception e
                    {:error :elmast/unreadable-answer :reason (ex-message e)}))))
            (catch Exception e
              {:error :elmast/helper-failed :reason (ex-message e)})
            (finally
              (try (Files/deleteIfExists f) (Files/deleteIfExists dir)
                   (catch Exception _ nil)))))))))

(defn- read-answer
  "One line of the helper's output -> the tree, or a map carrying `:error`."
  [line]
  (try
    (let [a (json/read-str line :key-fn keyword)]
      (if-let [e (:error a)] {:error :elmast/parse-failed :reason e} (:ok a)))
    (catch Exception e {:error :elmast/unreadable-answer :reason (ex-message e)})))

(defn- run-batch
  "`(f path tree-or-error)` for every path, one node process for all of them.
   A helper that dies answers an error for each path it did not reach."
  [paths f]
  (let [r (if (node-present?)
            (cached-runner)
            {:error :elmast/no-toolchain
             :reason "node is not on PATH, so the elm-syntax tree cannot be read"})]
    (if (map? r)
      (mapv #(f % r) paths)
      (let [proc (.start (doto (ProcessBuilder. ^java.util.List ["node" (str r) "--batch"])
                           (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD)))]
        (try
          (with-open [in (io/writer (.getOutputStream proc))]
            (doseq [p paths] (.write in (str p "\n"))))
          (with-open [out (io/reader (.getInputStream proc))]
            (mapv (fn [p]
                    (f p (if-let [line (.readLine ^java.io.BufferedReader out)]
                           (read-answer line)
                           {:error :elmast/helper-failed
                            :reason "the helper stopped before it reached this file"})))
                  paths))
          (finally (.destroy proc)))))))

(defrecord ElmSyntaxHost []
  port/IAstSource
  (available? [_]
    (let [a (run "module Probe exposing (x)\n\n\nx : Int\nx =\n    1\n")]
      (boolean (and (map? a) (not (:error a)) (:declarations a)))))
  (ast-of [_ source] (run source))
  port/IAstBatch
  (asts-of [_ paths f] (run-batch paths f)))

(def host
  "The default host. A value, so a caller can substitute another."
  (->ElmSyntaxHost))

(defn helper-source
  "The Elm source the committed JavaScript was compiled from."
  []
  (some-> (io/resource "elmast/src/Main.elm") slurp))
