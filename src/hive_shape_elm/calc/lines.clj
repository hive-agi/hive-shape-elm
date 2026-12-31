;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.calc.lines
  "Line arithmetic over source text. Pure CALCULATIONS: text and numbers in,
   text and numbers out, no file, subprocess, clock or registry.

   Lines are 1-based and INCLUSIVE at both ends, matching hive-shape's
   `{:start-line n :end-line n}` extent."
  (:require [clojure.string :as str]))

(def ^:const separator-lines
  "How many blank lines elm-format leaves between top-level declarations.

   TWO, where zig fmt and rustfmt leave one. Measured: elm-format rewrites any
   other spacing, so an edit that leaves one blank line produces source the
   tier's own `verify` then refuses."
  2)

(defn split-lines*
  "`s` -> its lines, KEEPING a trailing empty line, which
   `clojure.string/split-lines` drops."
  [s]
  (str/split (str s) #"\n" -1))

(defn line-count
  "How many lines `s` has, under `split-lines*`."
  [s]
  (count (split-lines* s)))

(defn slice
  "Lines `[start, end]` of `s`, 1-based inclusive, joined back.
   Out-of-range coordinates CLAMP; never throws."
  [s start end]
  (let [ls (split-lines* s)
        n (count ls)]
    (if (or (< end 1) (> start n) (> start end))
      ""
      (str/join "\n" (subvec (vec ls) (max 0 (dec start)) (min n end))))))

(defn splice
  "`s` with lines `[start, end]` replaced by `replacement`.

   nil DELETES the range; the empty string replaces it with ONE empty line.
   The two are different answers: `(seq \"\")` is nil, so testing truthiness
   here silently turns a replace into a delete."
  [s start end replacement]
  (let [ls (vec (split-lines* s))
        n (count ls)
        a (max 0 (dec start))
        b (min n end)
        head (subvec ls 0 (min a n))
        tail (subvec ls (max a b) n)
        mid (when (some? replacement) (split-lines* replacement))]
    (str/join "\n" (concat head mid tail))))

(defn blank-line?
  "True when line `n` of `s` exists and holds only whitespace."
  [s n]
  (let [ls (split-lines* s)]
    (and (pos? n) (<= n (count ls)) (str/blank? (nth ls (dec n))))))

(defn blank-run-after
  "How many consecutive blank lines follow line `end` in `s`."
  [s end]
  (loop [i (inc end), k 0]
    (if (blank-line? s i) (recur (inc i) (inc k)) k)))

(defn blank-run-before
  "How many consecutive blank lines precede line `start` in `s`."
  [s start]
  (loop [i (dec start), k 0]
    (if (blank-line? s i) (recur (dec i) (inc k)) k)))

(defn with-separator
  "Widen `[start, end]` over the blank lines that separate this declaration
   from its neighbour.

   Widens FORWARD over a whole run, then BACKWARD only when nothing followed.
   elm-format normalises top-level spacing to exactly `separator-lines`, so a
   delete that leaves the wrong number produces source the oracle rewrites,
   and `verify` would refuse the tier's own edit."
  [s start end]
  (let [after (blank-run-after s end)]
    (if (pos? after)
      [start (+ end after)]
      (let [before (blank-run-before s start)]
        (if (pos? before) [(- start before) end] [start end])))))

(defn ends-with-newline?
  "True when `s` ends in a newline, which is what elm-format always writes."
  [s]
  (str/ends-with? (str s) "\n"))

(defn ensure-trailing-newline
  "`s` with exactly one trailing newline."
  [s]
  (str (str/trimr (str s)) "\n"))

(defn contains-extent?
  "True when `[start, end]` is a real, in-range extent of `s`."
  [s start end]
  (let [n (line-count s)]
    (and (pos-int? start) (pos-int? end) (<= start end) (<= end n))))
