(ns blood-donor-registry.core
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.donor :as donor]
            [blood-donor-registry.handed :as handed]
            [blood-donor-registry.history :as history]
            [blood-donor-registry.principles :as principles]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.rewards :as rewards]
            [clojure.string :as str])
  (:gen-class))

(def donors-file "resources/donors.csv")

(def handed-file "resources/handed-rewards.csv")

(def history-file "resources/donations.csv")

(defn next-donation-text [donor]
  (when-let [next-date (registry/next-donation-date donor)]
    (str "(sledeća donacija od " (dates/format-date next-date) ")")))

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

(defn print-skipped [rows donors]
  (let [skipped (- (count rows) (count donors))]
    (when (pos? skipped)
      (println (str "Upozorenje: neispravni redovi u fajlu nisu prikazani ("
                    skipped ")")))))

(defn list-donors [file]
  (let [rows (registry/read-rows file)
        donors (registry/rows->donors rows)]
    (print-donors donors)
    (print-skipped rows donors)))

(defn print-donation [donor]
  (println "Upisana donacija za"
           (:first-name donor)
           (:last-name donor)
           "- ukupno"
           (:donations donor)))

(defn print-new-reward [donor]
  (when-let [{:keys [reward]} (rewards/new-reward (:donations donor))]
    (println "Čestitamo! Dobijena nagrada:" reward)))

(defn print-next-reward [donor]
  (let [donations (:donations donor)]
    (when-let [{:keys [reward]} (rewards/next-reward donations)]
      (println (str "Do nagrade " reward ": još "
                    (rewards/donations-left donations))))))

(defn print-principle [donor]
  (println "Princip Crvenog krsta:"
           (principles/principle-for (:donations donor))))

(defn print-too-early [donor]
  (println (str "Donacija nije upisana, "
                (:first-name donor) " " (:last-name donor)
                " može ponovo da daje krv od "
                (dates/format-date (registry/next-donation-date donor)))))

(defn print-wrong-age [donor today]
  (println (str "Donacija nije upisana, "
                (:first-name donor) " " (:last-name donor)
                " ima " (registry/age donor today) " godina, "
                "a krv daju osobe od " registry/min-age
                " do " registry/max-age " godina")))

(defn print-cannot-donate [donor today]
  (if (registry/right-age? donor today)
    (print-too-early donor)
    (print-wrong-age donor today)))

(defn print-refusal [file id today]
  (if-let [donors (registry/read-donors file)]
    (if-let [donor (registry/find-donor donors id)]
      (print-cannot-donate donor today)
      (println "Ne postoji donor sa ID" id))
    (println "Fajl ima neispravne redove, donacija nije upisana")))

(defn print-donated [donor]
  (print-donation donor)
  (print-new-reward donor)
  (print-next-reward donor)
  (print-principle donor))

(defn save-donation! [file history-file records donor donors]
  (csv/save-donors! file donors)
  (history/add-donation! history-file
                         (history/keep-last records donor)
                         (:id donor)
                         (dates/today)))

(defn donate! [file history-file id]
  (if-let [records (history/read-history history-file)]
    (let [today (dates/today)
          donors (registry/read-donors file)]
      (if-let [new-donors (registry/record-donation donors id today)]
        (do (save-donation! file history-file records
                            (registry/find-donor donors id) new-donors)
            (print-donated (registry/find-donor new-donors id)))
        (print-refusal file id today)))
    (println (str "Fajl istorije davanja ima neispravne redove, "
                  "donacija nije upisana"))))

(defn print-new-donor [donor]
  (println (str "Upisan novi donor: "
                (:first-name donor) " " (:last-name donor)
                ", ID " (:id donor))))

(defn problem-text [donor k]
  (case k
    :first-name "ime je prazno ili ima zarez"
    :last-name "prezime je prazno ili ima zarez"
    :gender (str "pol mora biti M ili Z, a ne " (:gender donor))
    :birth-date "datum rođenja mora biti GGGG-MM-DD i ne u budućnosti"
    :blood-type (str "nepoznata krvna grupa " (:blood-type donor))
    :phone (str "telefon nije ispravan: " (:phone donor))
    :email (str "email nije ispravan: " (:email donor))
    (str "neispravan podatak " (name k))))

(defn problems-text [donor]
  (let [problems (donor/invalid-keys donor)]
    (str/join ", " (map #(problem-text donor %) problems))))

(defn print-already-added [donor]
  (println (str "Donor nije upisan, "
                (:first-name donor) " " (:last-name donor)
                " je već u registru pod ID " (:id donor))))

(defn print-not-added [file fields]
  (if-let [donors (registry/read-donors file)]
    (let [donor (registry/new-donor donors fields)]
      (if (donor/valid-donor? donor)
        (print-already-added (registry/find-person donors donor))
        (println (str "Donor nije upisan: " (problems-text donor)))))
    (println "Fajl ima neispravne redove, donor nije upisan")))

(defn register! [file fields]
  (if-let [donors (registry/add-donor! file fields)]
    (print-new-donor (last donors))
    (print-not-added file fields)))

(defn contact-label [k]
  (if (= k :email)
    "email"
    "telefon"))

(defn print-contact [donor k]
  (println (str "Upisan " (contact-label k) " za "
                (:first-name donor) " " (:last-name donor) ": "
                (get donor k))))

(defn print-contact-refusal [file id value]
  (if-let [donors (registry/read-donors file)]
    (if-let [donor (registry/find-donor donors id)]
      (println (str "Kontakt nije upisan: "
                    (problems-text (registry/with-contact donor value))))
      (println "Ne postoji donor sa ID" id))
    (println "Fajl ima neispravne redove, kontakt nije upisan")))

(defn contact! [file id value]
  (if-let [donors (registry/set-contact! file id value)]
    (print-contact (registry/find-donor donors id) (registry/contact-key value))
    (print-contact-refusal file id value)))

(defn date-text [date]
  (when date
    (dates/format-date date)))

(defn print-handed [donor donations]
  (println (str "Uručena nagrada za "
                (:first-name donor) " " (:last-name donor) ": "
                (:reward (rewards/reward-for donations)))))

(defn not-handed-text [records donor donations date]
  (let [record (handed/find-record records (:id donor) donations)
        all-thresholds (map :donations rewards/rewards)]
    (cond
      record
      (str "nagrada je već uručena " (dates/format-date (:date record)))

      (not (donor/past-date? date))
      "datum mora biti GGGG-MM-DD i ne u budućnosti"

      (some #{donations} all-thresholds)
      (str "nagrada nije dobijena, donor ima " (:donations donor)
           " od " donations " davanja")

      :else
      (str "za " donations ". davanje ne postoji nagrada, samo za "
           (str/join ", " all-thresholds)))))

(defn print-not-handed [handed-file donor donations date]
  (if-let [records (handed/read-records handed-file)]
    (println (str "Uručenje nije upisano: "
                  (not-handed-text records donor donations date)))
    (println (str "Fajl uručenih nagrada ima neispravne redove, "
                  "uručenje nije upisano"))))

(defn hand! [file handed-file id donations date]
  (if-let [donor (registry/find-donor (registry/load-donors file) id)]
    (if (handed/hand! handed-file donor donations date)
      (print-handed donor donations)
      (print-not-handed handed-file donor donations date))
    (println "Ne postoji donor sa ID" id)))

(defn reward-names
  "Nil when there are no rewards."
  [some-rewards]
  (not-empty (str/join ", " (map :reward some-rewards))))

(defn waiting-text
  "Nil records mean a file with bad rows."
  [records donor]
  (if records
    (reward-names (handed/waiting-rewards records donor))
    "nepoznato, fajl uručenih nagrada ima neispravne redove"))

(defn waiting-line
  "Nil when nothing waits for the donor."
  [place records donor]
  (when-let [names (reward-names (handed/waiting-at place records donor))]
    (str "  " (:id donor) " "
         (:first-name donor) " " (:last-name donor) ": " names)))

(defn waiting-lines [place records donors]
  (remove nil? (map #(waiting-line place records %) donors)))

(defn print-group [title lines]
  (when (seq lines)
    (println title)
    (doseq [line lines]
      (println line))))

(defn print-waiting [records donors]
  (let [badges (waiting-lines :drive records donors)
        others (waiting-lines :ceremony records donors)]
    (print-group "Bedževi za uručenje na akciji:" badges)
    (print-group "Zahvalnice i plakete za uručenje na svečanosti:" others)
    (when (and (empty? badges) (empty? others))
      (println "Sve nagrade su uručene"))))

(defn list-waiting [file handed-file]
  (if-let [records (handed/read-records handed-file)]
    (let [rows (registry/read-rows file)
          donors (registry/rows->donors rows)]
      (print-waiting records donors)
      (print-skipped rows donors))
    (println (str "Fajl uručenih nagrada ima neispravne redove, "
                  "spisak nije prikazan"))))

(defn donor-details [donor records]
  [["ID" (:id donor)]
   ["Ime i prezime" (str (:first-name donor) " " (:last-name donor))]
   ["Pol" (:gender donor)]
   ["Rođen" (date-text (:birth-date donor))]
   ["Krvna grupa" (:blood-type donor)]
   ["Broj donacija" (:donations donor)]
   ["Nagrada" (:reward (rewards/reward-for (:donations donor)))]
   ["Čeka uručenje" (waiting-text records donor)]
   ["Sledeća nagrada" (:reward (rewards/next-reward (:donations donor)))]
   ["Donacija do sledeće nagrade" (rewards/donations-left (:donations donor))]
   ["Poslednja donacija" (date-text (:last-donation donor))]
   ["Sledeća donacija od" (date-text (registry/next-donation-date donor))]
   ["Telefon" (:phone donor)]
   ["Email" (:email donor)]])

(defn show [file handed-file id]
  (if-let [donor (registry/find-donor (registry/load-donors file) id)]
    (let [records (handed/read-records handed-file)]
      (doseq [[label value] (donor-details donor records)]
        (println (str label ": " (or value "-")))))
    (println "Ne postoji donor sa ID" id)))

(defn full-name [donor]
  (str (:first-name donor) " " (:last-name donor)))

(defn missing-dates [donor donations]
  (max 0 (- (:donations donor) (count donations))))

(defn date-lines
  "Numbers are known only when no date is missing."
  [donor donations]
  (let [days (map #(dates/format-date (:date %)) donations)]
    (if (pos? (missing-dates donor donations))
      (map #(str "  " %) days)
      (map #(str "  " %1 ". davanje: " %2) (iterate inc 1) days))))

(defn print-missing [donor donations]
  (let [missing (missing-dates donor donations)]
    (when (pos? missing)
      (println "  Broj davanja bez upisanog datuma:" missing))))

(defn print-history [records donor]
  (let [donations (history/donations-of (history/keep-last records donor)
                                        (:id donor))]
    (println (str (:id donor) " " (full-name donor)
                  ", ukupno davanja: " (:donations donor)))
    (doseq [line (date-lines donor donations)]
      (println line))
    (print-missing donor donations)))

(defn print-bad-history []
  (println (str "Fajl istorije davanja ima neispravne redove, "
                "istorija nije prikazana")))

(defn show-history [file history-file id]
  (if-let [donor (registry/find-donor (registry/load-donors file) id)]
    (if-let [records (history/read-history history-file)]
      (print-history records donor)
      (print-bad-history))
    (println "Ne postoji donor sa ID" id)))

(defn list-history [file history-file]
  (if-let [records (history/read-history history-file)]
    (let [rows (registry/read-rows file)
          donors (registry/rows->donors rows)]
      (doseq [donor donors]
        (print-history records donor))
      (print-skipped rows donors))
    (print-bad-history)))

(defn past-problem
  "Nil when the date can be added to the known dates."
  [donor known date]
  (if (donor/past-date? date)
    (let [day (dates/format-date date)
          close (some #(when (registry/too-close? donor date %) %) known)]
      (cond
        (some #{date} known)
        (str "davanje " day " je već upisano")

        (not (registry/right-age? donor date))
        (str "donor " day " nije imao od " registry/min-age
             " do " registry/max-age " godina")

        close
        (str day " je preblizu davanju " (dates/format-date close))))
    (str "datum mora biti GGGG-MM-DD i ne u budućnosti, a ne "
         (if (string? date) date (dates/format-date date)))))

(defn first-problem
  "Nil when every date is fine. New dates are also compared."
  [donor known dates]
  (when-let [date (first dates)]
    (or (past-problem donor known date)
        (recur donor (conj known date) (rest dates)))))

(defn save-past! [file history-file donors records id]
  (let [donations (history/donations-of records id)
        add-dates #(registry/add-past-donations % (map :date donations))
        new-donors (registry/update-donor donors id add-dates)]
    (csv/save-donors! file new-donors)
    (history/save-history! history-file records)
    (print-history records (registry/find-donor new-donors id))))

(defn add-past! [file history-file donors records donor dates]
  (let [id (:id donor)
        old-records (history/keep-last records donor)
        known (map :date (history/donations-of old-records id))]
    (if-let [problem (first-problem donor known dates)]
      (println "Ranija davanja nisu upisana:" problem)
      (save-past! file history-file donors
                  (history/add-dates old-records id dates) id))))

(defn past! [file history-file id dates]
  (let [donors (registry/read-donors file)
        records (history/read-history history-file)
        donor (registry/find-donor donors id)]
    (cond
      (nil? donors)
      (println "Fajl ima neispravne redove, ranija davanja nisu upisana")

      (nil? records)
      (println (str "Fajl istorije davanja ima neispravne redove, "
                    "ranija davanja nisu upisana"))

      (nil? donor)
      (println "Ne postoji donor sa ID" id)

      :else
      (add-past! file history-file donors records donor dates))))

(defn args->fields
  [[first-name last-name gender birth-date blood-type & contacts]]
  (into {:first-name first-name
         :last-name  last-name
         :gender     gender
         :birth-date (csv/convert-date birth-date)
         :blood-type blood-type}
        (map (fn [value] [(registry/contact-key value) value]) contacts)))

(defn parse-id [s]
  (when s
    (parse-long s)))

(def add-usage
  (str "lein run add <ime> <prezime> <pol M/Z> <rođen GGGG-MM-DD> "
       "<krvna-grupa> [telefon] [email]"))

(def contact-usage "lein run contact <id> <telefon ili email>")

(def hand-usage "lein run hand <id> <broj-donacija> [datum GGGG-MM-DD]")

(def past-usage "lein run past <id> <datum GGGG-MM-DD> [još datuma]")

(defn hand-date
  "Today when the date is left out."
  [s]
  (if s
    (csv/convert-date s)
    (dates/today)))

(defn print-help []
  (println "Komande:")
  (println "  lein run")
  (println "  lein run show <id>")
  (println "  lein run history [id]")
  (println "  lein run donate <id>")
  (println (str "  " past-usage))
  (println (str "  " hand-usage))
  (println "  lein run waiting")
  (println (str "  " add-usage))
  (println (str "  " contact-usage))
  (println "  lein run help"))

(defn run [file args]
  (case (first args)
    nil (list-donors file)
    "help" (print-help)
    "show" (if-let [id (parse-id (second args))]
             (show file handed-file id)
             (println "Upotreba: lein run show <id>"))
    "history" (if-let [id (parse-id (second args))]
                (show-history file history-file id)
                (if (second args)
                  (println "Upotreba: lein run history [id]")
                  (list-history file history-file)))
    "donate" (if-let [id (parse-id (second args))]
               (donate! file history-file id)
               (println "Upotreba: lein run donate <id>"))
    "past" (let [id (parse-id (second args))
                 dates (map csv/convert-date (drop 2 args))]
             (if (and id (seq dates))
               (past! file history-file id dates)
               (println "Upotreba:" past-usage)))
    "hand" (let [id (parse-id (second args))
                 donations (parse-id (nth args 2 nil))]
             (if (and id donations)
               (hand! file handed-file id donations
                      (hand-date (nth args 3 nil)))
               (println "Upotreba:" hand-usage)))
    "waiting" (list-waiting file handed-file)
    "add" (if (<= 6 (count args) 8)
            (register! file (args->fields (rest args)))
            (println "Upotreba:" add-usage))
    "contact" (let [id (parse-id (second args))]
                (if (and id (= 3 (count args)))
                  (contact! file id (nth args 2))
                  (println "Upotreba:" contact-usage)))
    (do (println "Nepoznata komanda:" (first args))
        (print-help))))

(defn -main [& args]
  (run donors-file args))
