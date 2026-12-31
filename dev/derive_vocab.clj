(ns derive-vocab
  "Regenerate `resources/hive_shape_elm/node-tags.edn` from elm-syntax itself.

   Parses stil4m/elm-syntax's OWN `Elm/Syntax/*.elm` sources with the
   elm-syntax helper and collects every custom-type constructor. Self-hosted:
   the parser reads the type declarations that define what it parses.

       clojure -Sdeps \"$(cat local.deps.edn)\" -M:test:no-runner \\
         -e \"(load-file \\\"dev/derive_vocab.clj\\\") (derive-vocab/-main)\"

   The package is located in the elm package cache. Pass a path to override."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [hive-shape-elm.boundary.elmast :as elmast]
            [hive-shape-elm.calc.ast :as ast]
            [hive-shape-elm.port :as port]))

(def ^:const default-package "stil4m/elm-syntax 7.3.9")

(defn find-syntax-dir
  "The `Elm/Syntax` directory of the newest cached elm-syntax, or nil."
  []
  (let [home (System/getProperty "user.home")]
    (->> (for [elm ["0.19.2" "0.19.1"]
               :let [d (io/file home ".elm" elm "packages" "stil4m" "elm-syntax")]
               :when (.isDirectory d)
               v (sort-by str (reverse (.listFiles d)))]
           (io/file v "src" "Elm" "Syntax"))
         (filter #(.isDirectory ^java.io.File %))
         first)))

(defn -main
  [& [override]]
  (let [dir (or (some-> override io/file) (find-syntax-dir))]
    (if-not (and dir (.isDirectory ^java.io.File dir))
      (println "elm-syntax is not in the package cache; pass its Elm/Syntax path")
      (let [files (->> (file-seq dir)
                       (filter #(str/ends-with? (str %) ".elm"))
                       (sort-by str))
            parsed (for [f files
                         :let [a (port/ast-of elmast/host (slurp f))]]
                     [(.getName ^java.io.File f) a])
            bad (filter #(:error (second %)) parsed)
            vocab (into (sorted-map)
                        (mapcat (comp ast/custom-types second))
                        (remove #(:error (second %)) parsed))
            answer {:source (str dir)
                    :package default-package
                    :types (count vocab)
                    :tags (reduce + 0 (map count (vals vocab)))
                    :vocab vocab}]
        (when (seq bad)
          (println "FILES THAT DID NOT PARSE, so the vocabulary is INCOMPLETE:")
          (doseq [[n a] bad] (println "  " n (:error a) (:reason a))))
        (spit "resources/hive_shape_elm/node-tags.edn"
              (with-out-str (pp/pprint answer)))
        (println (format "wrote %d types / %d constructors from %d files (%d unparsed)"
                         (:types answer) (:tags answer) (count files) (count bad)))))))
