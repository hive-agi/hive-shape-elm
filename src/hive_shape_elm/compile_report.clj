;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.compile-report
  "Pure: a finished `elm make` process to the write-check answer.

   The JSON report is parsed by hive-elm's `hive-elm.report/report-of`, passed
   in as `report-of`; this namespace parses nothing itself. With no
   `report-of`, the compiler's text is kept as ONE problem."
  (:require [clojure.string :as str]))

(def max-message-chars
  "Cap on the text kept as one problem's message."
  4000)

(defn- absolute
  "`path` as an absolute path: a relative one (elm names \"elm.json\") is
   resolved against `root`. nil stays nil."
  [root path]
  (when (and (string? path) (not (str/blank? path)))
    (if (str/starts-with? path "/") path (str root "/" path))))

(defn problem
  "One hive-elm problem as `{:file :line :column :title :message}`."
  [root p]
  {:file    (absolute root (:problem/path p))
   :line    (:problem/line p)
   :column  (:problem/column p)
   :title   (:problem/title p)
   :message (:problem/message p)})

(defn- text-of [{:keys [out err]}]
  (let [t (str/trim (str/join "\n" (remove str/blank? [err out])))]
    (if (> (count t) max-message-chars) (str (subs t 0 max-message-chars) "\n…") t)))

(defn text-problem
  "The compiler's whole text as one problem, located at nothing."
  [result]
  {:file nil :line nil :column nil :title "BUILD FAILED" :message (text-of result)})

(defn answer
  "`{:exit :out :err}` of `elm make` in `root` -> CheckAnswer plus `:problems`,
   `:root` and `:parser`. `report-of` is hive-elm's parser or nil. The run's
   `:output` is the compiler text only when nothing parsed it: a parsed
   report is carried whole by `:problems`."
  [root report-of {:keys [exit] :as result}]
  (let [ok?      (zero? exit)
        parsed   (when (and (not ok?) report-of)
                   (mapv #(problem root %) (:report/problems (report-of nil result))))
        problems (cond
                   ok?          []
                   (seq parsed) parsed
                   :else        [(text-problem result)])
        parser   (if (and report-of (not= "BUILD FAILED" (:title (first parsed))))
                   :hive-elm
                   :text)]
    {:ok       ok?
     :runs     [(cond-> {:gate "make" :ok ok?}
                  (and (not ok?) (= :text parser)) (assoc :output (text-of result)))]
     :problems problems
     :root     root
     :parser   parser}))
