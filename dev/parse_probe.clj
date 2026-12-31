(ns parse-probe
  "Measure the tier against real Elm and report four numbers SEPARATELY.

   The separation is the point: a tier can be byte-faithful and structurally
   empty at once, and reporting only the first three would be a lie by
   omission.

     SRC FIDELITY   files whose parse carries their own bytes back
     ROUND TRIP     files that survive render . parse unchanged
     KIND KNOWN     declarations whose tag maps to a kind
     STRUCTURED     declarations promoted to form data above the bytes

       clojure -Sdeps \"$(cat local.deps.edn)\" -M:test:no-runner \\
         -e \"(load-file \\\"dev/parse_probe.clj\\\") (parse-probe/-main \\\"<root>\\\")\""
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-elm.parse :as parse]
            [hive-shape-elm.render :as render]
            [hive-shape-elm.vocab :as vocab]))

(defn elm-files
  "Every .elm file under `root`, skipping build and dependency directories by
   path SEGMENT, never substring."
  [root]
  (let [artifact? (fn [f]
                    (some #{"elm-stuff" "node_modules" ".git" "review"}
                          (str/split (str f) #"/")))]
    (->> (file-seq (io/file root))
         (filter #(.isFile ^java.io.File %))
         (filter #(str/ends-with? (str %) ".elm"))
         (remove artifact?))))

(defn probe-file
  [f]
  (let [src (slurp f)
        p (parse/parse src)]
    (if (:error p)
      {:failed (str (.getName ^java.io.File f) ": " (:error p))}
      (let [structured (filter :structured? (:decls p))
            off (remove #(= (:src %) (render/render (dissoc % :src))) structured)]
        {:src-ok (= src (:src p))
         :round-trip (= src (render/render-file p))
         :decls (count (:decls p))
         :known (count (remove #(= :elm/unknown (:kind %)) (:decls p)))
         :structured (count structured)
         :render-off (mapv #(str (.getName ^java.io.File f) ": " (:name %)) off)
         :unstructured (mapv (juxt :kind :name) (remove :structured? (:decls p)))
         :tags (into #{} (map :tag) (:decls p))}))))

(defn- pct [a b] (if (zero? b) 0.0 (* 100.0 (/ (double a) b))))

(defn -main
  [& roots]
  (let [roots (or (seq roots) ["."])
        files (mapcat elm-files roots)
        _ (println (format "probing %d .elm files under %s"
                           (count files) (pr-str (vec roots))))
        rs (mapv probe-file files)
        ok (remove :failed rs)
        failed (filter :failed rs)
        n (count ok)
        decls (reduce + 0 (map :decls ok))
        structured (reduce + 0 (map :structured ok))
        off (mapcat :render-off ok)
        unstructured (mapcat :unstructured ok)
        seen (reduce into #{} (map :tags ok))]
    (println)
    (println (format "  files parsed        %d   (%d did not parse)" n (count failed)))
    (println (format "  declarations        %d" decls))
    (println)
    (println (format "  SRC FIDELITY        %.2f%%   %d/%d files carry their own bytes"
                     (pct (count (filter :src-ok ok)) n) (count (filter :src-ok ok)) n))
    (println (format "  ROUND TRIP          %.2f%%   %d/%d files survive render . parse"
                     (pct (count (filter :round-trip ok)) n) (count (filter :round-trip ok)) n))
    (println (format "  KIND KNOWN          %.2f%%   %d/%d declarations map to a kind"
                     (pct (reduce + 0 (map :known ok)) decls)
                     (reduce + 0 (map :known ok)) decls))
    (println (format "  STRUCTURED          %.2f%%   %d/%d declarations are form data"
                     (pct structured decls) structured decls))
    (println (format "  PARTS RENDER        %d of %d structured declarations render from parts to something other than their source"
                     (count off) structured))
    (println)
    (println (format "  unstructured        %s"
                     (pr-str (frequencies (map first unstructured)))))
    (println (format "  vocabulary          %d constructors from elm-syntax, %d declaration forms, %d tags seen here"
                     (:tags vocab/derived) (count vocab/declaration-constructors) (count seen)))
    (when (seq off)
      (println)
      (println "  structured but rendering wrong:")
      (doseq [o (take 10 off)] (println "   " o)))
    (when (seq failed)
      (println)
      (println "  files that did not parse:")
      (doseq [f (take 10 failed)] (println "   " (:failed f))))
    (println)
    (println "  STRUCTURED counts declarations whose parts render back to their")
    (println "  exact source. PARTS RENDER must be 0: it re-renders each of them")
    (println "  with :src removed.")
    (flush)))
