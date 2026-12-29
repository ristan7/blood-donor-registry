(ns blood-donor-registry.history
  (:require [blood-donor-registry.donor :as donor]
            [blood-donor-registry.records :as records]
            [clojure.spec.alpha :as s]))

(def record-keys [:donor-id :date])

(s/def ::donor-id pos-int?)
(s/def ::date donor/past-date?)

(s/def ::record
  (s/keys :req-un [::donor-id ::date]))

(defn append
  "Ignores an invalid record or the same day twice."
  [records record]
  (if (and (s/valid? ::record record)
           (not (some #{record} records)))
    (conj records record)
    records))

(defn donations-of [records donor-id]
  (sort-by :date (filter #(= donor-id (:donor-id %)) records)))

(defn read-history [file]
  (records/read-records file record-keys append))

(defn save-history! [file records]
  (records/save-records! file record-keys records))

(defn add-donation! [file records donor-id date]
  (save-history! file (append records {:donor-id donor-id :date date})))
