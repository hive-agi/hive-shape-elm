;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns measure
  "What the index answers over a real root. A DEV probe.

     (measure/coverage root)          call sites, counted off the syntax tree
                                      by this file's own walk, beside the
                                      index's account of them
     (measure/sample root 50 1223)    call edges drawn with a seed, each with
                                      its call line and its target's line, to
                                      be read by a person"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.collect :as collect]
            [hive-shape-elm.index :as index]
            [hive-shape-elm.port :as port]))

(defn- nodes-of [x]
  (cond (map? x) (cons x (mapcat nodes-of (vals x)))
        (sequential? x) (mapcat nodes-of x)))

(defn- operand
  "The variant an operand is, parentheses removed."
  [n]
  (let [t (get-in n [:value :type])]
    (if (= "parenthesized" t) (recur (get-in n [:value :parenthesized])) t)))

(defn count-calls
  "Call sites of one tree, counted without `calc.sites`: one per application,
   one per infix operator, and one per operand a pipe or a composition applies
   that is not itself an application or an operator expression."
  [tree]
  (reduce (fn [n v]
            (case (:type v)
              "application" (inc n)
              "operatorapplication"
              (let [{:keys [operator left right]} (:operatorapplication v)
                    applied (case operator "|>" [right] "<|" [left] (">>" "<<") [left right] [])]
                (+ n 1 (count (remove #(#{"application" "operatorapplication"} (operand %)) applied))))
              n))
          0
          (filter :type (nodes-of (:declarations tree)))))

(defn coverage
  "`{:counted n :stats {...} :seconds s :peak-mb m}` for `root`."
  [root]
  (let [counted (reduce + (port/asts-of elmast/host (mapv (comp str first) (:elm (collect/root-files root)))
                                        (fn [_ t] (if (:error t) 0 (count-calls t)))))
        _ (System/gc)
        rt (Runtime/getRuntime)
        used #(quot (- (.totalMemory rt) (.freeMemory rt)) 1048576)
        base (used)
        peak (atom 0)
        run? (atom true)
        watch (future (while @run? (swap! peak max (used)) (Thread/sleep 20)))
        t0 (System/nanoTime)
        a (index/index-module root {})
        s (/ (- (System/nanoTime) t0) 1e9)]
    (reset! run? false)
    @watch
    {:counted counted :stats (:stats a) :errors (count (:errors a))
     :edges (frequencies (map (juxt :rel :confidence) (:edges a)))
     :seconds s :heap-before-mb base :heap-peak-mb @peak}))

(defn sample
  "`n` call edges drawn with `seed`, each with the text of both ends."
  [root n seed]
  (let [a (index/index-module root {})
        node (into {} (map (juxt :id identity)) (:nodes a))
        line (memoize (fn [f] (str/split (slurp (io/file root f)) #"\n" -1)))
        text (fn [f l] (str/trim (nth (line f) (dec l) "")))
        pool (java.util.ArrayList. ^java.util.Collection
              (sort-by (juxt :from :to) (filter #(= :calls (:rel %)) (:edges a))))]
    (java.util.Collections/shuffle pool (java.util.Random. seed))
    (vec (for [{:keys [from to confidence] l :line} (take n pool)
               :let [f (node from) t (node to)
                     imports (filter #(re-find (re-pattern (str "^import " (:module t) "( |$)")) %)
                                     (line (:file f)))]]
           {:from from :to to :confidence confidence
            :call (str (:file f) ":" l "  " (text (:file f) l))
            :target (str (:file t) ":" (:name-line t) "  " (text (:file t) (:name-line t)))
            :import (first imports)}))))
