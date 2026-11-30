(ns blood-donor-registry.core
  (:require [clojure.string :as str])
  (:import [java.text SimpleDateFormat]
           [java.util Date TimeZone])
  (:gen-class))

(def donors-file "resources/donors.csv")

(def date-format
  (doto (SimpleDateFormat. "yyyy-MM-dd")
    (.setTimeZone (TimeZone/getTimeZone "UTC"))))

(defn parse-date [s]
  (when (re-find #"^\d{4}-\d{2}-\d{2}$" s)
    (.parse date-format s)))

(defn format-date [date]
  (.format date-format date))

(defn convert-date
  "Keeps bad text so the row fails validation."
  [s]
  (or (parse-date s) s))

(def donor-keys
  [:id :first-name :last-name :blood-type :donations :last-donation])

(def conversions {:id            parse-long
                  :first-name    identity
                  :last-name     identity
                  :blood-type    identity
                  :donations     parse-long
                  :last-donation convert-date})

(defn convert [k v]
  ((get conversions k) v))

(defn parse [text]
  (map #(str/split % #",") (str/split-lines text)))

(defn row->donor [row]
  (reduce (fn [donor [k v]] (assoc donor k (convert k v)))
          {}
          (map vector donor-keys row)))

(def blood-types #{"0+" "0-" "A+" "A-" "B+" "B-" "AB+" "AB-"})

(defn non-blank-string? [s]
  (and (string? s) (not (str/blank? s))))

(defn optional-date? [x]
  (or (nil? x) (instance? Date x)))

(def donor-validations {:id            pos-int?
                        :first-name    non-blank-string?
                        :last-name     non-blank-string?
                        :blood-type    blood-types
                        :donations     nat-int?
                        :last-donation optional-date?})

(defn valid-donor? [validations donor]
  (every? (fn [[k valid?]] (valid? (get donor k)))
          validations))

(defn donor->csv-row [donor]
  (let [row (map donor donor-keys)]
    (str/join "," (map #(if (instance? Date %) (format-date %) %) row))))

(defn donors->csv [donors]
  (str/join "\n" (map donor->csv-row donors)))

(defn save-donors! [file donors]
  (spit file (donors->csv donors)))

(defn find-donor [donors id]
  (some #(when (= id (:id %)) %) donors))

(defn append
  "Ignores an invalid donor or a taken id."
  [donors donor]
  (if (and (valid-donor? donor-validations donor)
           (nil? (find-donor donors (:id donor))))
    (conj (vec donors) donor)
    donors))

(defn next-id [donors]
  (inc (reduce max 0 (map :id donors))))

(defn add-donor [donors first-name last-name blood-type]
  (append donors {:id         (next-id donors)
                  :first-name first-name
                  :last-name  last-name
                  :blood-type blood-type
                  :donations  0}))

(defn load-donors
  "Skips invalid rows and repeated ids."
  [file]
  (->> (slurp file)
       parse
       (map row->donor)
       (reduce append [])))

(defn donors-by-blood-type [blood-type donors]
  (filter #(= blood-type (:blood-type %)) donors))

(defn top-donors [n donors]
  (take n (sort-by :donations > donors)))

(defn count-by-blood-type [donors]
  (frequencies (map :blood-type donors)))

(defn total-donations [donors]
  (reduce + (map :donations donors)))

(defn add-donation [donor date]
  (-> donor
      (update-in [:donations] inc)
      (assoc :last-donation date)))

(defn record-donation [donors id date]
  (when (find-donor donors id)
    (mapv (fn [donor]
            (if (= (:id donor) id)
              (add-donation donor date)
              donor))
          donors)))

(defn valid-file? [file]
  (= (count (parse (slurp file)))
     (count (load-donors file))))

(defn record-donation! [file id date]
  (when (valid-file? file)
    (when-let [donors (record-donation (load-donors file) id date)]
      (save-donors! file donors)
      donors)))

(defn add-donor! [file first-name last-name blood-type]
  (when (valid-file? file)
    (let [donors (load-donors file)
          new-donors (add-donor donors first-name last-name blood-type)]
      (when (> (count new-donors) (count donors))
        (save-donors! file new-donors)
        new-donors))))

(def days-between-donations 90)

(def day-millis (* 24 60 60 1000))

(defn next-donation-date [last-donation]
  (Date. (+ (.getTime last-donation)
            (* days-between-donations day-millis))))

(defn can-donate? [last-donation today]
  (not (.before today (next-donation-date last-donation))))

(defn donor-can-donate? [donor today]
  (let [last-donation (:last-donation donor)]
    (or (nil? last-donation)
        (can-donate? last-donation today))))

(def rewards [{:donations 10 :reward "Zahvalnica"}
              {:donations 25 :reward "Srebrna značka"}
              {:donations 50 :reward "Zlatna značka"}
              {:donations 75 :reward "Plaketa"}
              {:donations 100 :reward "Povelja"}])

(defn earned-rewards [donations]
  (take-while #(>= donations (:donations %)) rewards))

(defn reward-for [donations]
  (last (earned-rewards donations)))

(defn donors-with-reward
  "Matches only the highest earned reward."
  [reward-name donors]
  (filter #(= reward-name (-> % :donations reward-for :reward)) donors))

(defn next-donation-text [donor]
  (when-let [last-donation (:last-donation donor)]
    (str "(sledeća donacija od "
         (format-date (next-donation-date last-donation))
         ")")))

(defn donor->line [donor]
  (str/join " " (remove nil? [(:id donor)
                              (:first-name donor)
                              (:last-name donor)
                              (:blood-type donor)
                              (:donations donor)
                              (:reward (reward-for (:donations donor)))
                              (next-donation-text donor)])))

(defn print-donors [donors]
  (doseq [donor donors]
    (println (donor->line donor))))

(defn print-donation [donor]
  (println "Upisana donacija za"
           (:first-name donor)
           (:last-name donor)
           "- ukupno"
           (:donations donor)))

(defn print-too-early [donor]
  (println (str "Donacija nije upisana, "
                (:first-name donor) " " (:last-name donor)
                " može ponovo da daje krv od "
                (format-date (next-donation-date (:last-donation donor))))))

(defn donate! [file id]
  (if-not (valid-file? file)
    (println "Fajl ima neispravne redove, donacija nije upisana")
    (let [today (Date.)
          donor (find-donor (load-donors file) id)]
      (if-not donor
        (println "Ne postoji donor sa ID" id)
        (if (donor-can-donate? donor today)
          (print-donation (find-donor (record-donation! file id today) id))
          (print-too-early donor))))))

(defn print-new-donor [donor]
  (println (str "Upisan novi donor: "
                (:first-name donor) " " (:last-name donor)
                ", ID " (:id donor))))

(defn register! [file first-name last-name blood-type]
  (if-not (valid-file? file)
    (println "Fajl ima neispravne redove, donor nije upisan")
    (if-let [donors (add-donor! file first-name last-name blood-type)]
      (print-new-donor (last donors))
      (println "Donor nije upisan, proverite ime i krvnu grupu"))))

(defn parse-id [s]
  (when s
    (parse-long s)))

(defn run [file args]
  (case (first args)
    "donate" (if-let [id (parse-id (second args))]
               (donate! file id)
               (println "Upotreba: lein run donate <id>"))
    "add" (let [[_ first-name last-name blood-type] args]
            (if blood-type
              (register! file first-name last-name blood-type)
              (println "Upotreba: lein run add <ime> <prezime> <krvna-grupa>")))
    (print-donors (load-donors file))))

(defn -main [& args]
  (run donors-file args))
