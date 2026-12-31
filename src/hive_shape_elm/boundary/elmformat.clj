;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.boundary.elmformat
  "`IFormatter` over the real `elm-format`. The ONLY namespace that spells the
   command.

   `--stdin` means no temp file and no directory at all, which is what makes
   this oracle a function of the source alone. The command itself is resolved
   through `command`, because elm-format is commonly installed per project
   under `node_modules/.bin` rather than on PATH; `HIVE_SHAPE_ELM_FORMAT`
   names it when it is not on PATH."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-elm.port :as port]
            [hive-shape.lang.toolchain :as toolchain]))

(def ^:const env-var "HIVE_SHAPE_ELM_FORMAT")

(def ^:dynamic *command*
  "An explicit elm-format path, outranking the env var and PATH.

   The seam a test binds when elm-format lives in a project's node_modules."
  nil)

(def ^:const tool :elm-format)

(defn- node-bin-candidates
  "Where a per-project or per-user elm-format install puts the executable."
  []
  (let [home (System/getProperty "user.home")]
    [(toolchain/search-upward (System/getProperty "user.dir")
                              "node_modules/.bin/elm-format")
     (str home "/.local/bin/elm-format")
     (str home "/.npm-global/bin/elm-format")
     (str home "/node_modules/.bin/elm-format")]))

(defn derive-elm-format
  "Find elm-format without being told. nil when it is genuinely absent.

   The tier's own knowledge: elm-format is almost always installed per project
   under node_modules/.bin, so a bare PATH lookup finds nothing on a machine
   where it is perfectly well installed."
  []
  (toolchain/first-executable (node-bin-candidates)))

(toolchain/register-deriver! tool derive-elm-format)

(defn resolution
  "Which rung decided, and what it chose: `{:binary :source :executable?}`.

   `*command*` outranks everything, then config.edn, then the env var, then
   the deriver, then PATH."
  []
  (if-let [c (not-empty (str *command*))]
    {:binary c :source :bound :executable? (toolchain/executable? c)}
    (toolchain/resolve-binary tool {:env env-var :default "elm-format"})))

(defn persist!
  "Record a DERIVED elm-format path in config.edn, so the next process is told
   rather than searching. Answers the resolution plus `:persisted?`."
  []
  (toolchain/persist! tool {:env env-var :default "elm-format"}))

(defn command
  "The elm-format executable to run."
  []
  (:binary (resolution)))

(defn available?
  "True iff elm-format can run right now. Never throws."
  []
  (try
    ;; elm-format has no --version flag; --help is the cheapest probe that
    ;; proves the binary is executable.
    (zero? (:exit (sh/sh (command) "--help")))
    (catch java.io.IOException _ false)
    (catch Exception _ false)))

(defn format-source
  "`source` -> `{:source formatted}`, or `{:error ...}`.

   A refusal (`:elm-format/refused`) means elm-format could not parse the
   source, which is distinct from elm-format being absent. When the spawn
   itself throws, `toolchain/unrunnable` says WHICH failure it was: an absent
   or non-executable binary (a config answer that names the rung that resolved
   it and the config.edn key to set) or a host that can no longer spawn
   anything (a restart answer). The two used to share one sentence that sent
   the reader to config.edn even when config.edn was not the problem."
  [source]
  (let [r (resolution)]
    (try
      (let [{:keys [exit out err]} (sh/sh (:binary r) "--stdin" :in source)]
        (if (zero? exit)
          {:source out}
          {:error :elm-format/refused
           :reason (str/trim (or err (str "elm-format exited " exit)))}))
      (catch java.io.IOException _
        (toolchain/unrunnable tool r))
      (catch Exception e
        {:error :elm-format/failed :reason (ex-message e)}))))

(defrecord ElmFormatOracle []
  port/IFormatter
  (formatter-available? [_] (available?))
  (format-source [_ source] (format-source source)))

(def oracle
  "The default oracle. A value, so a caller can substitute another."
  (->ElmFormatOracle))

(defn identity-oracle
  "An `IFormatter` that answers its input unchanged.

   For tests of everything ABOVE the oracle: with it every well-formed render
   is clean by construction, so a failure is the tier's and not elm-format's."
  []
  (reify port/IFormatter
    (formatter-available? [_] true)
    (format-source [_ source] {:source source})))
