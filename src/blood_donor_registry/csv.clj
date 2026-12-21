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
                  :email         identity})

(defn convert [k v]
  ((get conversions k) v))

(defn parse [text]
  (->> (str/split-lines text)
       (remove str/blank?)
       (map #(str/split % #","))))

(defn row->donor
  "Leaves out empty fields."
  [row]
  (reduce (fn [donor [k v]]
            (if (str/blank? v)
              donor
              (assoc donor k (convert k v))))
          {}
          (map vector donor-keys row)))

(defn donor->csv-row [donor]
  (let [row (map donor donor-keys)]
    (str/join "," (map #(if (instance? Date %) (dates/format-date %) %) row))))

(defn donors->csv [donors]
  (str/join "\n" (map donor->csv-row donors)))

(defn save-donors! [file donors]
  (spit file (donors->csv donors)))
