;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns carto-probe
  "What hive-carto does with an Elm root once this tier is registered. A DEV
   probe: it needs hive-carto on the classpath, which this library must never
   depend on.

   It runs carto's own scan pipeline, promotion, form handlers and rename over
   a COPY of `root`, without carto's store: `search` is a lookup in the
   entries carto promoted, `callers` and `callees` read the edges carto
   promoted, and `*locate*` answers from those entries instead of an index
   query. The store, its embeddings and its ranking are NOT exercised.

     (carto-probe/run root {:qn \"Duration/format\" :new-name \"render\"
                            :constructor \"Shape/Msg.Move\" :pattern [from to]})"
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.handlers.foreign-rewrite :as frw]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.tier :as tier]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]
            [hive-shape-elm.descriptor :as d]
            [hive-shape.lang.registry :as tiers]))

(defn- payload [r]
  (if-let [t (:text r)] (json/read-str t :key-fn keyword) r))

(defn- brief [m]
  (into {} (map (fn [[k v]] [k (if (and (string? v) (> (count v) 160)) (str (subs v 0 160) "...") v)]))
        (dissoc m :new-content :form-data)))

(defn scan
  "Carto's own scan of `root` through the registered tier."
  [root]
  (tiers/register! d/descriptor)
  (let [t (tier/tier-for-path "x.elm")
        r (pipeline/analyze-project! (ta/analyzer t) root {})]
    (assoc (pipeline/->scan r) :tier t)))

(defn- locator [root {:keys [outlines tier]}]
  (let [at (into {} (for [o outlines f (:forms o)] [(:qn f) f]))]
    (fn [qn _]
      (when-let [f (at qn)]
        {:qn qn :file (str root "/" (:file f)) :line (:line f) :end-line (:end-line f) :tier tier}))))

(defn run
  "Every verb once; answers a map verb -> what carto answered."
  [root {:keys [qn new-name constructor pattern search]}]
  (let [{:keys [entries edges status warnings] :as s} (scan root)
        ask (fn [f m] (brief (payload (f (merge {:scope root :reindex? false :check? false} m)))))
        file-of (fn [q] (:file ((locator root s) q nil)))]
    (binding [fops/*locate* (locator root s)
              ftx/*root-of* (constantly root)
              frw/*tiers* (constantly [(:tier s)])]
      (array-map
       :scan {:status status :entries (count entries) :edges (count edges) :warnings warnings}
       :search (vec (take 5 (filter #(str/includes? % search) (sort (keys entries)))))
       :callers (mapv (juxt :from :rel :line :confidence) (filter #(= qn (:to %)) edges))
       :callees (mapv (juxt :to :rel :line :confidence) (filter #(= qn (:from %)) edges))
       :refs (count (:sites (ports/refs-of (:tier s) root qn {})))
       :rename-preview (ask ftx/rename-symbol {:qn qn :new-name new-name :preview? true})
       :rename-constructor (ask ftx/rename-symbol {:qn constructor :new-name "Renamed" :preview? true})
       :read-form (ask fops/read-form {:qn qn})
       :read-constructor (ask fops/read-form {:qn constructor})
       :rewrite (ask frw/rewrite {:pattern (first pattern) :to (second pattern) :qn qn :preview? true})
       :rewrite-expression (ask frw/rewrite {:pattern "f __a" :to "g __a" :lang "elm" :preview? true})
       :write-constructor (ask fops/write-form {:qn constructor :new-body
                                                (str (last (str/split constructor #"\.")) " Int Int")})
       :by-line (let [f (io/file (file-of qn))]
                  (ask fops/read-form {:file (str f) :target-line (:line ((locator root s) qn nil))}))
       :insert (ask fops/insert-form {:after qn :new-body "probeAdded : Int\nprobeAdded =\n    1"})
       :delete (ask fops/delete-form {:qn qn})))))
