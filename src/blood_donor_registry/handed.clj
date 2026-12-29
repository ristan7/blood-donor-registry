(ns blood-donor-registry.handed
  (:require [blood-donor-registry.donor :as donor]
            [blood-donor-registry.records :as records]
            [blood-donor-registry.rewards :as rewards]
            [clojure.spec.alpha :as s]))

(def record-keys [:donor-id :donations :date])

(def thresholds (set (map :donations rewards/rewards)))

(s/def ::donor-id pos-int?)
(s/def ::donations thresholds)
(s/def ::date donor/past-date?)

(s/def ::record
  (s/keys :req-un [::donor-id ::donations ::date]))

(defn valid-record? [record]
  (s/valid? ::record record))

(defn find-record [records donor-id donations]
  (some #(when (and (= donor-id (:donor-id %))
                    (= donations (:donations %)))
           %)
        records))

(defn handed? [records donor-id donations]
  (some? (find-record records donor-id donations)))

(defn waiting-rewards [records donor]
  (remove #(handed? records (:id donor) (:donations %))
          (rewards/earned-rewards (:donations donor))))

(defn waiting-at [place records donor]
  (filter #(= place (:place %)) (waiting-rewards records donor)))

(defn waiting? [records donor donations]
  (boolean (some #(= donations (:donations %))
                 (waiting-rewards records donor))))

(defn hand
  "Nil for a reward that is not earned or already handed over."
  [records donor donations date]
  (let [record {:donor-id  (:id donor)
                :donations donations
                :date      date}]
    (when (and (valid-record? record)
               (waiting? records donor donations))
      (conj (vec records) record))))

(defn append
  "Ignores an invalid or a repeated record."
  [records record]
  (if (and (valid-record? record)
           (not (handed? records (:donor-id record) (:donations record))))
    (conj records record)
    records))

(defn read-records [file]
  (records/read-records file record-keys append))

(defn hand!
  "Nil when nothing is saved."
  [file donor donations date]
  (when-let [records (read-records file)]
    (when-let [new-records (hand records donor donations date)]
      (records/save-records! file record-keys new-records)
      new-records)))
