(ns blood-donor-registry.handed
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.donor :as donor]
            [blood-donor-registry.rewards :as rewards]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]))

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

(defn parse-records
  "Nil when the text has bad rows."
  [text]
  (let [rows (csv/parse text)
        records (reduce append [] (map #(csv/row->map record-keys %) rows))]
    (when (= (count rows) (count records))
      records)))

(defn read-records
  "The file appears with the first handed over reward."
  [file]
  (if (.exists (io/file file))
    (parse-records (slurp file))
    []))

(defn save-records! [file records]
  (spit file (str/join "\n" (map #(csv/map->csv-row record-keys %) records))))

(defn hand! [file donor donations date]
  (when-let [records (read-records file)]
    (when-let [new-records (hand records donor donations date)]
      (save-records! file new-records)
      new-records)))
