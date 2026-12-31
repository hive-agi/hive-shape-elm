;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.toolchain-test
  "The tier's two projections of `hive-shape.lang.toolchain`.

   A helper cached by its source ALONE goes stale when the toolchain that runs
   it moves, and a host that cannot spawn any process must not be reported as a
   missing or misconfigured tool. Both facts belong to every language tier;
   this suite pins the elm tier's use of the shared answer to them, so a
   regression is caught in the tier and not only upstream."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.boundary.elmformat :as elmformat]
            [hive-shape.lang.toolchain :as tc]))

;; =============================================================================
;; The staging cache key covers node, not only the committed helper
;; =============================================================================

(deftest the-staging-key-covers-node-not-only-the-helper-source
  (let [texts ["Elm.Main = /* compiled */" "require('./elmast.js')"]]
    (testing "the same helper under a moved node keys to a different directory"
      (is (not= (#'elmast/cache-key texts "v20.11.0")
                (#'elmast/cache-key texts "v22.3.0"))
          "a helper unpacked under one node must not be served under another"))
    (testing "a regenerated helper under the same node does too"
      (is (not= (#'elmast/cache-key texts "v20.11.0")
                (#'elmast/cache-key (conj texts "// rebuilt") "v20.11.0"))
          "a rebuilt elmast.js keys fresh, so the stale unpack is not served"))
    (testing "deterministic, and the unknown-node case is still a value"
      (is (= (#'elmast/cache-key texts "v20") (#'elmast/cache-key texts "v20")))
      (is (= (#'elmast/cache-key texts nil) (#'elmast/cache-key texts ""))
          "a node that could not be asked keys as the empty banner, not a throw"))
    (testing "the key is a bounded hex string, usable as a directory name"
      (is (re-matches #"[0-9a-f]{24}" (#'elmast/cache-key texts "v20"))))))

;; =============================================================================
;; The formatter tells an absent binary from a host that cannot spawn
;; =============================================================================

(deftest an-absent-elm-format-is-a-config-answer
  (binding [elmformat/*command* "/definitely/no/such/elm-format-xyzzy"]
    (let [a (elmformat/format-source "f = 1\n")]
      (is (= :elm-format/no-toolchain (:error a))
          "an absent binary is answered, never thrown")
      (is (re-find #"config\.edn" (:reason a))
          "and the reader is pointed at the config key that fixes it")
      (is (:resolution a) "the rung that resolved the binary is reported"))))

(deftest a-host-that-cannot-spawn-is-not-sent-to-config-edn
  (testing "the elm tier's tool keyword classifies a spawn failure as a HOST fault"
    (let [a (tc/unrunnable elmformat/tool
                           {:binary "/bin/sh" :source :derived :executable? true})]
      (is (= :elm-format/host-cannot-spawn (:error a)))
      (is (re-find #"restart" (:reason a)))
      (is (not (re-find #"set \[:formatters" (:reason a)))
          "a host fault must not send the reader to config.edn"))))
