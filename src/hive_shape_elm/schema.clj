;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-elm.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-elm.schema
  "The tier's DOMAIN: its value objects, as malli schemas. One definition per
   shape; every contract elsewhere is a projection of one of these.

   `:kind` is CLOSED (this tier's vocabulary) and `:tag` is OPEN (elm-syntax's,
   which grows when it does). Every Decl carries `:src`, its own exact bytes;
   `:structured?` says separately whether anything above the bytes was
   promoted."
  (:require [hive-shape-elm.policy.kind :as kind]
            [malli.core :as m]
            [clojure.string :as str]))

(def Kind
  (into [:enum :elm/unknown :elm/constructor] (sort kind/kinds)))

(def Tag
  "An elm-syntax discriminator. Open, because elm-syntax's universe grows."
  [:string {:min 1}])

(def Extent
  "A declaration's span, 1-based and inclusive at both ends. hive-shape's
   spelling: a `[start end]` vector here throws inside every TCK law."
  [:map {:closed true}
   [:start-line pos-int?]
   [:end-line pos-int?]])

(def Decl
  [:map
   [:id :string]
   [:kind Kind]
   [:tag Tag]
   [:name :string]
   [:module :string]
   [:src :string]
   [:line pos-int?]
   [:end-line pos-int?]
   [:exported :boolean]
   [:test :boolean]
   [:name-line {:optional true} pos-int?]
   [:name-col {:optional true} pos-int?]
   [:name-end-col {:optional true} pos-int?]
   [:structured? {:optional true} :boolean]])

(def Text
  "A non-blank part of source text."
  [:and :string [:fn {:error/message "blank"} #(not (str/blank? %))]])

(def Constructor
  [:map {:closed true}
   [:name Text]
   [:arguments [:sequential Text]]])

(def Form
  "A declaration as FORM DATA: a kind and its parts (`calc.form`), with no
   position and no `:src` required. What a caller writes to generate a
   declaration."
  [:multi {:dispatch :kind}
   [:elm/fn
    [:map
     [:kind [:= :elm/fn]]
     [:name Text]
     [:arguments {:optional true} [:sequential Text]]
     [:body Text]
     [:signature {:optional true} Text]
     [:documentation {:optional true} Text]]]
   [:elm/type-alias
    [:map
     [:kind [:= :elm/type-alias]]
     [:name Text]
     [:generics {:optional true} [:sequential Text]]
     [:type-annotation Text]
     [:documentation {:optional true} Text]]]
   [:elm/custom-type
    [:map
     [:kind [:= :elm/custom-type]]
     [:name Text]
     [:generics {:optional true} [:sequential Text]]
     [:constructors [:sequential {:min 1} Constructor]]
     [:documentation {:optional true} Text]]]
   [:elm/port
    [:map
     [:kind [:= :elm/port]]
     [:name Text]
     [:type-annotation Text]]]])

(def Node
  "What `:validate` admits: a Decl, a Form, or a whole file."
  [:or
   Decl
   Form
   [:map
    [:kind [:= :elm/file]]
    [:src :string]
    [:module {:optional true} [:maybe :string]]
    [:decls {:optional true} [:sequential Decl]]]])

(def Site
  "One occurrence of a name, as `refs` answers it.

   `:module` is the QUALIFIER the source wrote, empty for an unqualified
   reference. It is evidence, not resolution: it says how the site was
   spelled, not which declaration it reaches."
  [:map
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:end-col pos-int?]
   [:kind [:enum :def :use]]
   [:module {:optional true} :string]
   [:text {:optional true} :string]])

(def VerifyAnswer
  [:map
   [:ok :boolean]
   [:reason {:optional true} :keyword]
   [:detail {:optional true} :string]])

(defn node?
  "True iff `x` is a Node. The descriptor's `:validate` entry. Never throws."
  [x]
  (try (m/validate Node x) (catch Exception _ false)))

(defn decl? [x] (try (m/validate Decl x) (catch Exception _ false)))
(defn extent? [x] (try (m/validate Extent x) (catch Exception _ false)))
(defn site? [x] (try (m/validate Site x) (catch Exception _ false)))
