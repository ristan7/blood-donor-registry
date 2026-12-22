(ns blood-donor-registry.csv
  (:require [blood-donor-registry.dates :as dates]
            [clojure.string :as str])
  (:import [java.util Date]))

(defn convert-date
  "Keeps bad text so the row fails validation."
  [s]
  (or (dates/parse-date s) s))

(def donor-keys
  [:id :first-name :last-name :gender :birth-date :blood-type :donations
   :last-donation :phone :email])

(def conversions {:id            parse-long
                  :first-name    identity
                  :last-name     identity
                  :gender        identity
                  :birth-date    convert-date
                  :blood-type    identity
                  :donations     parse-long
                  :last-donation convert-date
                  :phone         identity
                  :email         identity
                  :donor-id      parse-long
                  :date          convert-date})

(defn convert [k v]
  ((get conversions k) v))

(defn parse [text]
  (->> (str/split-lines text)
       (remove str/blank?)
       (map #(str/split % #","))))

(defn row->map
  "Leaves out empty fields."
  [ks row]
  (reduce (fn [m [k v]]
            (if (str/blank? v)
              m
              (assoc m k (convert k v))))
          {}
          (map vector ks row)))

(defn row->donor [row]
  (row->map donor-keys row))

(defn map->csv-row [ks m]
  (let [row (map m ks)]
    (str/join "," (map #(if (instance? Date %) (dates/format-date %) %) row))))

(defn donor->csv-row [donor]
  (map->csv-row donor-keys donor))

(defn donors->csv [donors]
  (str/join "\n" (map donor->csv-row donors)))

(defn save-donors! [file donors]
  (spit file (donors->csv donors)))
