;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns compiler-judge
  "The Elm compiler as the judge of `refs` and `index`. A DEV probe.

   `elm make` stops at a module that fails, so one compile after a removal
   names only the first users. Here the DEFINITION alone is renamed, the
   compiler's complaints are renamed where it points, and it compiles again,
   until it accepts the project. The places visited are the compiler's own
   list of the sites of that name; nothing of this tier's resolution is used
   to find them.

   Works on a COPY: `root` is written to. It must compile, tests included, so
   its elm.json lists `tests` as a source directory.

     (compiler-judge/judge root 30 1223)"
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-shape-elm.boundary.packages :as packages]
            [hive-shape-elm.index :as index]
            [hive-shape-elm.refs :as refs]))

(defn- elm-env
  "This process's environment with ELM_HOME set to the cache the tier reads,
   so that a contained run compiles into its own cache."
  []
  (assoc (into {} (System/getenv)) "ELM_HOME" (packages/elm-home)))

(defn- compile!
  "`elm make` over every module -> nil when it compiles, else its problems as
   `[{:file :title :region :text}]`."
  [root modules]
  (let [{:keys [err]} (apply sh/sh (concat ["elm" "make"] modules
                                           ["--report=json" "--output=/dev/null" :dir root :env (elm-env)]))
        i (str/index-of err "{\"type\"")]
    (when i
      (let [j (json/read-str (subs err i) :key-fn keyword)]
        (or (seq (for [e (:errors j) p (:problems e)]
                   {:file (:path e) :title (:title p) :region (:region p)
                    :text (str/join (map #(if (map? %) (:string %) %) (:message p)))}))
            [{:title (:title j) :text (pr-str (:message j))}])))))

(defn- rel-to [root path]
  (if (str/starts-with? (str path) "/")
    (str (.relativize (.toPath (.getCanonicalFile (io/file root))) (.toPath (io/file path))))
    path))

(defn- word-at
  "The place of `nm` as a whole word in the region's lines, as [line col],
   nearest to the region's start; nil when the region does not hold it."
  [ls nm {{sl :line sc :column} :start {el :line} :end}]
  (let [re (re-pattern (str "(?<![A-Za-z0-9_])" nm "(?![A-Za-z0-9_])"))]
    (first (for [l (range sl (inc el))
                 :let [m (re-matcher re (nth ls (dec l) ""))
                       from (if (= l sl) (max 0 (dec sc)) 0)]
                 :when (.find m from)]
             [l (inc (.start m))]))))

(defn- signature-above
  "The compiler reports a signature left behind (NAME MISMATCH) at the
   definition; the old name stands at the start of a line above it."
  [ls nm {{l :line} :start}]
  (some (fn [n] (when (str/starts-with? (str/triml (nth ls (dec n) "")) (str nm " :"))
                  [n (inc (str/index-of (nth ls (dec n)) nm))]))
        (range l 0 -1)))

(defn- rename-at! [f nm new [l c]]
  (let [ls (vec (str/split (slurp f) #"\n" -1))
        s (nth ls (dec l))]
    (spit f (str/join "\n" (assoc ls (dec l)
                                  (str (subs s 0 (dec c)) new (subs s (+ (dec c) (count nm)))))))))

(defn- original-column
  "Undo the shift earlier renames on the same line gave a column."
  [seen grow [f l c]]
  (- c (* grow (count (filter (fn [[f' l' c']] (and (= f f') (= l l') (< c' c))) seen)))))

(defn compiler-sites
  "The compiler's list of the sites of `nm`, defined at `def-site`:
   `{:sites #{[file line col]} :end :compiles | :stuck, :problem p}`. The
   root is restored before this answers."
  [root modules nm {:keys [file line col]}]
  (let [new (str nm "Zz") before (atom {})
        touch! (fn [rel at]
                 (let [f (io/file root rel)]
                   (swap! before #(if (% rel) % (assoc % rel (slurp f))))
                   (rename-at! f nm new at)))]
    (try
      (touch! file [line col])
      (loop [now #{[file line col]} n 0]
        (let [problems (compile! root modules)
              hits (into #{}
                         (keep (fn [{f :file :keys [region title]}]
                                 (when region
                                   (let [rel (rel-to root f)
                                         ls (str/split (slurp (io/file root rel)) #"\n" -1)]
                                     (when-let [[l c] (if (= "NAME MISMATCH" title)
                                                        (signature-above ls nm region)
                                                        (word-at ls nm region))]
                                       [rel l c])))))
                         problems)
              done (fn [end p]
                     {:sites (into #{} (map (fn [[f l c]] [f l (original-column now 2 [f l c])])) now)
                      :rounds n :end end :problem p})]
          (cond
            (nil? problems) (done :compiles nil)
            (or (empty? hits) (> n 60)) (done :stuck (first problems))
            :else
            ;; rightmost first, so one line's renames do not move each other
            (let [shifted (fn [now [f l c]]
                            (into #{} (map (fn [[f' l' c' :as s]]
                                             (if (and (= f f') (= l l') (> c' c)) [f' l' (+ 2 c')] s)))
                                  now))]
              (recur (reduce (fn [now [f l c :as hit]]
                               (touch! f [l c])
                               (conj (shifted now hit) hit))
                             now (sort-by (juxt first second (comp - #(nth % 2))) hits))
                     (inc n))))))
      (finally (doseq [[rel text] @before] (spit (io/file root rel) text))))))

(defn- owner
  "The declaration of `answer` that holds line `l` of `f`."
  [answer f l]
  (:id (last (sort-by :line (filter #(and (= f (:file %)) (<= (:line %) l (:end-line %))
                                          (not= "Module" (:label %)) (nil? (:parent %)))
                                    (:nodes answer))))))

(defn compare-one
  "One declaration: the compiler's sites against `refs`, and the declarations
   holding them against the index's incoming edges."
  [root modules answer {:keys [id]}]
  (let [{:keys [sites error reason]} (refs/refs root id {})]
    (if error
      {:id id :error error :reason reason}
      (let [d (first (filter #(= :def (:kind %)) sites))
            judged (compiler-sites root modules (:text d) d)
            ours (into #{} (map (juxt :file :line :col)) sites)
            users (into #{} (comp (keep (fn [[f l _]] (owner answer f l))) (remove #{id})) (:sites judged))
            ;; a constructor's own type holds it and does not use it
            holder (owner answer (:file d) (:line d))
            callers (into #{} (comp (filter #(and (= id (:to %)) (#{:calls :usage} (:rel %)))) (map :from))
                          (:edges answer))]
        (merge {:id id :sites (count ours) :callers (count callers)
                :only-compiler (set/difference (:sites judged) ours)
                :only-refs (set/difference ours (:sites judged))
                :callers-only-compiler (disj (set/difference users callers) holder)
                :callers-only-index (set/difference callers users)}
               (select-keys judged [:rounds :end :problem]))))))

(defn judge
  "Judge `n` declarations of `root` drawn with `seed`, each used somewhere."
  [root n seed]
  (let [answer (index/index-module root {})
        modules (mapv :file (filter #(= "Module" (:label %)) (:nodes answer)))
        used (into #{} (comp (filter #(#{:calls :usage} (:rel %))) (map :to)) (:edges answer))
        pool (java.util.ArrayList. ^java.util.Collection
              (sort-by :id (filter #(and (used (:id %)) (re-matches #".*\w" (:name %))) (:nodes answer))))]
    (java.util.Collections/shuffle pool (java.util.Random. seed))
    (when-let [p (compile! root modules)]
      (throw (ex-info "the root does not compile before the first rename" {:problem (first p)})))
    (mapv #(compare-one root modules answer %) (take n pool))))
