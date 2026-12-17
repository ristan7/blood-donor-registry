(ns blood-donor-registry.core-test
  (:require [blood-donor-registry.core :as core]
            [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.test-data :refer [donors jelena marko
                                                    temp-file]]
            [clojure.string :as str]
            [midje.sweet :refer [=> fact provided]]))

(defn donated-on [file id]
  (with-out-str (core/donate! file id))
  (:last-donation (registry/find-donor (registry/load-donors file) id)))

(fact "main runs with the donors file"
  (core/-main "donate" "2") => nil
  (provided
    (core/run core/donors-file ["donate" "2"]) => nil))

(fact "donor->line shows the donor and the reward"
  (core/donor->line marko) => "1 Marko Petrovic A+ 12 Zahvalnica"
  (core/donor->line jelena) => "2 Jelena Nikolic 0- 3")

(fact "donor->line shows when the donor can give blood again"
  (core/donor->line (assoc jelena :last-donation #inst "2026-01-01"))
  => "2 Jelena Nikolic 0- 3 (sledeća donacija od 2026-04-01)"
  (core/donor->line (assoc marko :last-donation #inst "2026-01-01"))
  => "1 Marko Petrovic A+ 12 Zahvalnica (sledeća donacija od 2026-04-01)")

(fact "run prints all donors"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/run file [])))
    => ["1 Marko Petrovic A+ 12 Zahvalnica"
        "2 Jelena Nikolic 0- 3"
        "3 Stefan Jovanovic B+ 27 Srebrna značka"
        "4 Ana Ilic AB+ 51 Zlatna značka"]))

(fact "run warns about bad rows it did not show"
  (let [file (temp-file)]
    (spit file (str "1,Marko,Petrovic,A+,12\n"
                    "5,Mila,Savic,a+,7\n"
                    "2,Jelena,Nikolic,0-,3\n"
                    "7,Nina"))
    (str/split-lines (with-out-str (core/run file [])))
    => ["1 Marko Petrovic A+ 12 Zahvalnica"
        "2 Jelena Nikolic 0- 3"
        "Upozorenje: neispravni redovi u fajlu nisu prikazani (2)"]))

(fact "run reads the file only once"
  (let [file (temp-file)]
    (str/split-lines (with-out-str (core/run file [])))
    => ["2 Jelena Nikolic 0- 3"]
    (provided
      (slurp file) => "2,Jelena,Nikolic,0-,3" :times 1)))

(fact "run says when the command is unknown"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/run file ["dnoate" "3"])))
    => ["Nepoznata komanda: dnoate"
        "Komande:"
        "  lein run"
        "  lein run donate <id>"
        "  lein run add <ime> <prezime> <krvna-grupa>"
        "  lein run help"]))

(fact "help shows every command"
  (str/split-lines (with-out-str (core/run "donors.csv" ["help"])))
  => ["Komande:"
      "  lein run"
      "  lein run donate <id>"
      "  lein run add <ime> <prezime> <krvna-grupa>"
      "  lein run help"])

(fact "donate records a donation for the id"
  (core/run "donors.csv" ["donate" "2"]) => nil
  (provided
    (core/donate! "donors.csv" 2) => nil))

(fact "parse-id turns text into a number"
  (core/parse-id "2") => 2
  (core/parse-id "abc") => nil
  (core/parse-id nil) => nil)

(fact "donate without a good id prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["donate"])))
  => ["Upotreba: lein run donate <id>"]
  (str/split-lines (with-out-str (core/run "donors.csv" ["donate" "abc"])))
  => ["Upotreba: lein run donate <id>"])

(fact "donate! says who got the donation"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/donate! file 2)))
    => ["Upisana donacija za Jelena Nikolic - ukupno 4"]))

(fact "donate! writes today as the last donation"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (with-out-str (core/donate! file 2))
    (let [jelena (registry/find-donor (registry/load-donors file) 2)]
      (dates/format-date (:last-donation jelena))
      => (dates/format-date (dates/today)))))

(fact "donate! uses the Belgrade day after midnight"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (donated-on file 2) => #inst "2026-12-16"
    (provided
      (dates/now) => #inst "2026-12-15T23:30:00Z")))

(fact "donate! reads the file only once"
  (let [file (temp-file)]
    (str/split-lines (with-out-str (core/donate! file 2)))
    => ["Upisana donacija za Jelena Nikolic - ukupno 4"]
    (provided
      (slurp file) => "2,Jelena,Nikolic,0-,3" :times 1)))

(fact "donate! does not record a donation that is too early"
  (let [file (temp-file)
        today (dates/today)]
    (csv/save-donors! file [(assoc jelena :last-donation today)])
    (str/split-lines (with-out-str (core/donate! file 2)))
    => [(str "Donacija nije upisana, Jelena Nikolic može ponovo "
             "da daje krv od "
             (dates/format-date (dates/next-donation-date today)))]
    (:donations (first (registry/load-donors file))) => 3))

(fact "donate! says when there is no donor"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/donate! file 99)))
    => ["Ne postoji donor sa ID 99"]))

(fact "donate! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file "1,Marko,Petrovic,A+,12\n5,Mila,Savic,a+,7")
    (str/split-lines (with-out-str (core/donate! file 1)))
    => ["Fajl ima neispravne redove, donacija nije upisana"]))

(fact "add command registers a new donor"
  (core/run "donors.csv" ["add" "Mila" "Savic" "0+"]) => nil
  (provided
    (core/register! "donors.csv" "Mila" "Savic" "0+") => nil))

(fact "register! says who was added"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file "Mila" "Savic" "0+")))
    => ["Upisan novi donor: Mila Savic, ID 5"]))

(fact "register! reads the file only once"
  (let [file (temp-file)]
    (str/split-lines (with-out-str (core/register! file "Mila" "Savic" "0+")))
    => ["Upisan novi donor: Mila Savic, ID 3"]
    (provided
      (slurp file) => "1,Marko,Petrovic,A+,12\n2,Jelena,Nikolic,0-,3"
      :times 1)))

(fact "register! says when the donor is not added"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file "Mila" "Savic" "X")))
    => ["Donor nije upisan: nepoznata krvna grupa X"]))

(fact "register! says every problem with the new donor"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file "" " " "X")))
    => [(str "Donor nije upisan: ime je prazno, prezime je prazno, "
             "nepoznata krvna grupa X")]))

(fact "problem-text explains each wrong key"
  (core/problem-text marko :first-name) => "ime je prazno"
  (core/problem-text marko :last-name) => "prezime je prazno"
  (core/problem-text marko :blood-type) => "nepoznata krvna grupa A+"
  (core/problem-text marko :id) => "neispravan podatak id")

(fact "register! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file "1,Marko,Petrovic,A+,12\n5,Mila,Savic,a+,7")
    (str/split-lines (with-out-str (core/register! file "Ivan" "Ivic" "B+")))
    => ["Fajl ima neispravne redove, donor nije upisan"]))

(fact "add without all data prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["add" "Mila"])))
  => ["Upotreba: lein run add <ime> <prezime> <krvna-grupa>"])
