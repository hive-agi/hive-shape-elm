;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.boundary.elmmake
  "`elm make` over ONE edited file, run in the Elm project that owns it: the
   nearest directory above the file holding an elm.json.

   The ONLY namespace that runs elm make for a write check. The JSON report is
   parsed by hive-elm's `hive-elm.report/report-of`, resolved softly; when
   hive-elm is absent the compiler text is kept as one problem."
  (:require [clojure.java.io :as io]
            [hive-addon.host :as host]
            [hive-shape-elm.compile-report :as report])
  (:import [java.lang ProcessHandle]
           [java.util List]
           [java.util.concurrent TimeUnit]))

(def ^:dynamic *command*
  "An explicit elm path, outranking the project's node_modules/.bin/elm and
   PATH. The seam a test binds, e.g. to a path that does not exist."
  nil)

(def default-timeout-ms
  "Bound on one write check's compile."
  30000)

(def report-of-sym
  "hive-elm's report parser, resolved at call time."
  'hive-elm.report/report-of)

(defn report-of
  "hive-elm's `report-of`, or nil when hive-elm is not on the classpath."
  []
  (some-> (host/resolve-var report-of-sym) deref))

(defn project-root
  "The nearest directory at or above `file`'s directory holding an elm.json,
   as an absolute path; nil when there is none."
  [file]
  (loop [d (some-> (io/file file) .getAbsoluteFile .getParentFile)]
    (cond
      (nil? d) nil
      (.isFile (io/file d "elm.json")) (.getPath d)
      :else (recur (.getParentFile d)))))

(defn elm-command
  "The elm to run in `root`: `*command*`, else the project's own pinned
   binary in node_modules/.bin, else `elm` on PATH."
  [root]
  (or (not-empty (str *command*))
      (let [local (io/file root "node_modules" ".bin" "elm")]
        (when (.canExecute local) (.getPath local)))
      "elm"))

(defn- exec!
  "Run `argv` in `dir`, bounded by `timeout-ms`. -> {:exit :out :err} |
   {:timeout? true} | {:absent? true :message s}."
  [argv dir timeout-ms]
  (let [proc (try (.start (doto (ProcessBuilder. ^List (vec argv)) (.directory (io/file dir))))
                  (catch java.io.IOException e e))]
    (if (instance? java.io.IOException proc)
      {:absent? true :message (ex-message proc)}
      (let [^Process proc proc
            err (future (slurp (.getErrorStream proc)))
            out (future (slurp (.getInputStream proc)))]
        (if (.waitFor proc (long timeout-ms) TimeUnit/MILLISECONDS)
          {:exit (.exitValue proc) :out @out :err @err}
          (do (doseq [h (iterator-seq (.iterator (.descendants (.toHandle proc))))]
                (.destroyForcibly ^ProcessHandle h))
              (.destroyForcibly (.toHandle proc))
              {:timeout? true}))))))

(defn check-project
  "Compile `modules` (absolute paths) in ONE `elm make` run inside the Elm
   project at `root`. -> CheckAnswer plus `:problems`, `:root` and `:parser`,
   or a Failure whose `:reason` is :elm-absent or :timeout."
  ([root modules] (check-project root modules nil))
  ([root modules {:keys [timeout-ms]}]
   (let [elm (elm-command root)
         ms  (or timeout-ms default-timeout-ms)
         r   (exec! (-> [elm "make"] (into modules) (conj "--report=json" "--output=/dev/null"))
                    root ms)]
     (cond
       (:absent? r)
       {:error (str "elm is not available (" elm "): " (:message r))
        :reason :elm-absent :root root}

       (:timeout? r)
       {:error (str "elm make did not finish within " ms " ms; not measured")
        :reason :timeout :root root}

       :else (report/answer root (report-of) r)))))
