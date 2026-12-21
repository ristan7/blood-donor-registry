(ns blood-donor-registry.core
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.rewards :as rewards]
            [clojure.string :as str])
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
                              (:gender donor)
                              (:blood-type donor)
                              (:donations donor)
                              (:reward (rewards/reward-for (:donations donor)))
                              (next-donation-text donor)])))

(defn print-donors [donors]
  (doseq [donor donors]
    (println (donor->line donor))))

(defn list-donors [file]
  (let [rows (registry/read-rows file)
        donors (registry/rows->donors rows)
        skipped (- (count rows) (count donors))]
    (print-donors donors)
    (when (pos? skipped)
      (println (str "Upozorenje: neispravni redovi u fajlu nisu prikazani ("
                    skipped ")")))))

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

(defn print-refusal [file id]
  (if-let [donors (registry/read-donors file)]
    (if-let [donor (registry/find-donor donors id)]
      (print-too-early donor)
      (println "Ne postoji donor sa ID" id))
    (println "Fajl ima neispravne redove, donacija nije upisana")))

(defn donate! [file id]
  (if-let [donors (registry/record-donation! file id (dates/today))]
    (print-donation (registry/find-donor donors id))
    (print-refusal file id)))

(defn print-new-donor [donor]
  (println (str "Upisan novi donor: "
                (:first-name donor) " " (:last-name donor)
                ", ID " (:id donor))))

(defn problem-text [donor k]
  (case k
    :first-name "ime je prazno"
    :last-name "prezime je prazno"
    :gender (str "pol mora biti M ili Z, a ne " (:gender donor))
    :birth-date "datum rođenja mora biti GGGG-MM-DD i ne u budućnosti"
    :blood-type (str "nepoznata krvna grupa " (:blood-type donor))
    (str "neispravan podatak " (name k))))

(defn print-problems [donor]
  (let [problems (registry/invalid-keys registry/donor-validations donor)]
    (println (str "Donor nije upisan: "
                  (str/join ", " (map #(problem-text donor %) problems))))))

(defn print-not-added [file fields]
  (if-let [donors (registry/read-donors file)]
    (print-problems (registry/new-donor donors fields))
    (println "Fajl ima neispravne redove, donor nije upisan")))

(defn register! [file fields]
  (if-let [donors (registry/add-donor! file fields)]
    (print-new-donor (last donors))
    (print-not-added file fields)))

(defn args->fields [[first-name last-name gender birth-date blood-type]]
  {:first-name first-name
   :last-name  last-name
   :gender     gender
   :birth-date (csv/convert-date birth-date)
   :blood-type blood-type})

(defn parse-id [s]
  (when s
    (parse-long s)))

(def add-usage
  "lein run add <ime> <prezime> <pol M/Z> <rođen GGGG-MM-DD> <krvna-grupa>")

(defn print-help []
  (println "Komande:")
  (println "  lein run")
  (println "  lein run donate <id>")
  (println (str "  " add-usage))
  (println "  lein run help"))

(defn run [file args]
  (case (first args)
    nil (list-donors file)
    "help" (print-help)
    "donate" (if-let [id (parse-id (second args))]
               (donate! file id)
               (println "Upotreba: lein run donate <id>"))
    "add" (if (= 6 (count args))
            (register! file (args->fields (rest args)))
            (println "Upotreba:" add-usage))
    (do (println "Nepoznata komanda:" (first args))
        (print-help))))

(defn -main [& args]
  (run donors-file args))
