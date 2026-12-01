(ns blood-donor-registry.core
  (:require [blood-donor-registry.dates :as dates]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.rewards :as rewards]
            [clojure.string :as str])
  (:import [java.util Date])
  (:gen-class))

(def donors-file "resources/donors.csv")

(defn next-donation-text [donor]
  (when-let [last-donation (:last-donation donor)]
    (str "(sledeća donacija od "
         (dates/format-date (dates/next-donation-date last-donation))
         ")")))

(defn donor->line [donor]
  (str/join " " (remove nil? [(:id donor)
                              (:first-name donor)
                              (:last-name donor)
                              (:blood-type donor)
                              (:donations donor)
                              (:reward (rewards/reward-for (:donations donor)))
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
                (dates/format-date
                 (dates/next-donation-date (:last-donation donor))))))

(defn donate! [file id]
  (if-not (registry/valid-file? file)
    (println "Fajl ima neispravne redove, donacija nije upisana")
    (let [today (Date.)
          donor (registry/find-donor (registry/load-donors file) id)]
      (if-not donor
        (println "Ne postoji donor sa ID" id)
        (if (registry/donor-can-donate? donor today)
          (print-donation
           (registry/find-donor (registry/record-donation! file id today) id))
          (print-too-early donor))))))

(defn print-new-donor [donor]
  (println (str "Upisan novi donor: "
                (:first-name donor) " " (:last-name donor)
                ", ID " (:id donor))))

(defn register! [file first-name last-name blood-type]
  (if-not (registry/valid-file? file)
    (println "Fajl ima neispravne redove, donor nije upisan")
    (if-let [donors (registry/add-donor! file first-name last-name blood-type)]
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
    (print-donors (registry/load-donors file))))

(defn -main [& args]
  (run donors-file args))
