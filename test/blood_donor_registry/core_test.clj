(ns blood-donor-registry.core-test
  (:require [blood-donor-registry.core :as core]
            [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.handed :as handed]
            [blood-donor-registry.history :as history]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.test-data :refer [bad-row donors jelena
                                                    jelena-row marko
                                                    marko-row mila-fields
                                                    rows temp-file]]
            [clojure.string :as str]
            [midje.sweet :refer [=> fact provided]]))

(defn donated-on [file id]
  (with-out-str (core/donate! file (temp-file) id))
  (:last-donation (registry/find-donor (registry/load-donors file) id)))

(def today (dates/today))

(def help-lines
  ["Komande:"
   "  lein run"
   "  lein run show <id>"
   "  lein run history [id]"
   "  lein run donate <id>"
   "  lein run past <id> <datum GGGG-MM-DD> [još datuma]"
   "  lein run hand <id> <broj-donacija> [datum GGGG-MM-DD]"
   "  lein run waiting"
   (str "  lein run add <ime> <prezime> <pol M/Z> "
        "<rođen GGGG-MM-DD> <krvna-grupa> [telefon] [email]")
   "  lein run contact <id> <telefon ili email>"
   "  lein run help"])

(fact "main runs with the donors file"
  (core/-main "donate" "2") => nil
  (provided
    (core/run core/donors-file ["donate" "2"]) => nil))

(fact "donor->line shows when the donor can give blood again"
  (core/donor->line (assoc jelena :last-donation #inst "2026-01-01"))
  => (str "2 Jelena Nikolic Z 0- 3 Bedž za 1. davanje "
          "(sledeća donacija od 2026-05-01)")
  (core/donor->line (assoc marko :last-donation #inst "2026-01-01"))
  => (str "1 Marko Petrovic M A+ 12 Zahvalnica za 10. davanje "
          "(sledeća donacija od 2026-04-01)"))

(fact "run prints all donors"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/run file [])))
    => ["1 Marko Petrovic M A+ 12 Zahvalnica za 10. davanje"
        "2 Jelena Nikolic Z 0- 3 Bedž za 1. davanje"
        "3 Stefan Jovanovic M B+ 27 Zahvalnica za 20. davanje"
        "4 Ana Ilic Z AB+ 51 Plaketa za 50. davanje"]))

(fact "run warns about bad rows it did not show"
  (let [file (temp-file)]
    (spit file (str "1,Marko,Petrovic,M,1990-05-14,A+,12\n"
                    "5,Mila,Savic,Z,2000-01-01,a+,7\n"
                    "2,Jelena,Nikolic,Z,1998-11-02,0-,3\n"
                    "7,Nina"))
    (str/split-lines (with-out-str (core/run file [])))
    => ["1 Marko Petrovic M A+ 12 Zahvalnica za 10. davanje"
        "2 Jelena Nikolic Z 0- 3 Bedž za 1. davanje"
        "Upozorenje: neispravni redovi u fajlu nisu prikazani (2)"]))

(fact "run says when the command is unknown"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/run file ["dnoate" "3"])))
    => (into ["Nepoznata komanda: dnoate"] help-lines)))

(fact "help shows every command"
  (str/split-lines (with-out-str (core/run "donors.csv" ["help"])))
  => help-lines)

(fact "donate records a donation for the id"
  (core/run "donors.csv" ["donate" "2"]) => nil
  (provided
    (core/donate! "donors.csv" core/history-file 2) => nil))

(fact "donate without a good id prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["donate"])))
  => ["Upotreba: lein run donate <id>"]
  (str/split-lines (with-out-str (core/run "donors.csv" ["donate" "abc"])))
  => ["Upotreba: lein run donate <id>"])

(fact "donate! congratulates on the donation that earns a reward"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc marko :donations 19)])
    (str/split-lines (with-out-str (core/donate! file (temp-file) 1)))
    => ["Upisana donacija za Marko Petrovic - ukupno 20"
        "Čestitamo! Dobijena nagrada: Zahvalnica za 20. davanje"
        "Do nagrade Plaketa za 35. davanje: još 15"
        "Princip Crvenog krsta: Jedinstvo"]))

(fact "donate! uses the Belgrade day after midnight"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (donated-on file 2) => #inst "2026-12-16"
    (provided
      (dates/now) => #inst "2026-12-15T23:30:00Z")))

(fact "donate! reads each file only once"
  (let [file (temp-file)
        history-file (temp-file)]
    (str/split-lines (with-out-str (core/donate! file history-file 2)))
    => ["Upisana donacija za Jelena Nikolic - ukupno 4"
        "Do nagrade Bedž za 5. davanje: još 1"
        "Princip Crvenog krsta: Nezavisnost"]
    (provided
      (slurp file) => "2,Jelena,Nikolic,Z,1998-11-02,0-,3" :times 1
      (slurp history-file) => "" :times 1)))

(fact "donate! adds the donation to the history"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file donors)
    (spit history-file "1,2026-03-01")
    (with-out-str (core/donate! file history-file 2))
    (history/read-history history-file)
    => [{:donor-id 1 :date #inst "2026-03-01"} {:donor-id 2 :date today}]))

(fact "donate! keeps the previous last donation in the history"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file [(assoc marko :last-donation #inst "2026-03-01")])
    (with-out-str (core/donate! file history-file 1))
    (history/read-history history-file)
    => [{:donor-id 1 :date #inst "2026-03-01"} {:donor-id 1 :date today}]))

(fact "a refused donation is not in the history"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file [(assoc jelena :last-donation today)])
    (with-out-str (core/donate! file history-file 2))
    (slurp history-file) => ""))

(fact "donate! changes nothing when the history has bad rows"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file donors)
    (spit history-file "abc")
    (str/split-lines (with-out-str (core/donate! file history-file 2)))
    => ["Fajl istorije davanja ima neispravne redove, donacija nije upisana"]
    (registry/load-donors file) => donors
    (slurp history-file) => "abc"))

(fact "donate! does not record a donation that is too early"
  (let [file (temp-file)
        today (dates/today)]
    (csv/save-donors! file [(assoc jelena :last-donation today)])
    (str/split-lines (with-out-str (core/donate! file (temp-file) 2)))
    => [(str "Donacija nije upisana, Jelena Nikolic može ponovo "
             "da daje krv od "
             (dates/format-date (dates/add-months today 4)))]
    (:donations (first (registry/load-donors file))) => 3))

(fact "donate! says when the donor is not the right age"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc jelena :birth-date #inst "1950-01-01")])
    (str/split-lines (with-out-str (core/donate! file (temp-file) 2)))
    => [(str "Donacija nije upisana, Jelena Nikolic ima 76 godina, "
             "a krv daju osobe od 18 do 65 godina")]
    (provided
      (dates/now) => #inst "2026-12-21T10:00:00Z")))

(fact "donate! says when there is no donor"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/donate! file (temp-file) 99)))
    => ["Ne postoji donor sa ID 99"]))

(fact "donate! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file (rows (str marko-row ",abc") jelena-row))
    (str/split-lines (with-out-str (core/donate! file (temp-file) 2)))
    => ["Fajl ima neispravne redove, donacija nije upisana"]
    (slurp file) => (rows (str marko-row ",abc") jelena-row)))

(fact "add command registers a new donor"
  (core/run "donors.csv" ["add" "Mila" "Savic" "Z" "2000-01-01" "0+"]) => nil
  (provided
    (core/register! "donors.csv" mila-fields) => nil))

(fact "args->fields reads the birth date"
  (core/args->fields ["Mila" "Savic" "Z" "2000-01-01" "0+"]) => mila-fields
  (:birth-date (core/args->fields ["Mila" "Savic" "Z" "1.1.2000." "0+"]))
  => "1.1.2000.")

(fact "args->fields takes a phone and an email at the end"
  (core/args->fields ["Mila" "Savic" "Z" "2000-01-01" "0+"
                      "mila@example.com" "0641234567"])
  => (assoc mila-fields :phone "0641234567" :email "mila@example.com"))

(fact "register! says who was added"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file mila-fields)))
    => ["Upisan novi donor: Mila Savic, ID 5"]))

(fact "register! says every problem with the new donor"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register!
                                    file
                                    (assoc mila-fields
                                           :first-name ""
                                           :last-name " "
                                           :gender "X"
                                           :blood-type "X"))))
    => [(str "Donor nije upisan: ime je prazno ili ima zarez, "
             "prezime je prazno ili ima zarez, "
             "pol mora biti M ili Z, a ne X, nepoznata krvna grupa X")]))

(fact "problem-text explains each wrong key"
  (core/problem-text marko :first-name) => "ime je prazno ili ima zarez"
  (core/problem-text marko :last-name)
  => "prezime je prazno ili ima zarez"
  (core/problem-text marko :gender) => "pol mora biti M ili Z, a ne M"
  (core/problem-text marko :birth-date)
  => "datum rođenja mora biti GGGG-MM-DD i ne u budućnosti"
  (core/problem-text marko :blood-type) => "nepoznata krvna grupa A+"
  (core/problem-text (assoc marko :phone "+38164") :phone)
  => "telefon nije ispravan: +38164"
  (core/problem-text (assoc marko :email "abc") :email)
  => "email nije ispravan: abc"
  (core/problem-text marko :id) => "neispravan podatak id")

(fact "register! says when the person is already in the registry"
  (let [file (temp-file)
        fields (assoc (dissoc marko :id :donations) :first-name "marko")]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file fields)))
    => ["Donor nije upisan, Marko Petrovic je već u registru pod ID 1"]
    (registry/load-donors file) => donors))

(fact "register! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file (rows marko-row bad-row))
    (str/split-lines (with-out-str (core/register! file mila-fields)))
    => ["Fajl ima neispravne redove, donor nije upisan"]))

(fact "add without all data prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["add" "Mila"])))
  => [(str "Upotreba: lein run add <ime> <prezime> <pol M/Z> "
           "<rođen GGGG-MM-DD> <krvna-grupa> [telefon] [email]")])

(fact "contact command sets a contact for the id"
  (core/run "donors.csv" ["contact" "1" "0641234567"]) => nil
  (provided
    (core/contact! "donors.csv" 1 "0641234567") => nil))

(fact "contact without an id and a contact prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["contact" "1"])))
  => ["Upotreba: lein run contact <id> <telefon ili email>"]
  (str/split-lines (with-out-str (core/run "donors.csv"
                                           ["contact" "abc" "0641234567"])))
  => ["Upotreba: lein run contact <id> <telefon ili email>"])

(fact "contact! says what was saved"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/contact! file 1 "064 123 4567")))
    => ["Upisan telefon za Marko Petrovic: +381641234567"]
    (str/split-lines (with-out-str (core/contact! file 1 "Marko@Example.com")))
    => ["Upisan email za Marko Petrovic: marko@example.com"]))

(fact "contact! says why the contact was not saved"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/contact! file 1 "064")))
    => ["Kontakt nije upisan: telefon nije ispravan: +38164"]
    (str/split-lines (with-out-str (core/contact! file 99 "0641234567")))
    => ["Ne postoji donor sa ID 99"]
    (registry/load-donors file) => donors))

(fact "contact! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file (rows marko-row bad-row))
    (str/split-lines (with-out-str (core/contact! file 1 "0641234567")))
    => ["Fajl ima neispravne redove, kontakt nije upisan"]))

(fact "show prints everything about one donor"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc marko
                                   :last-donation #inst "2026-10-15"
                                   :phone "+381641234567")])
    (str/split-lines (with-out-str (core/show file (temp-file) 1)))
    => ["ID: 1"
        "Ime i prezime: Marko Petrovic"
        "Pol: M"
        "Rođen: 1990-05-14"
        "Krvna grupa: A+"
        "Broj donacija: 12"
        "Nagrada: Zahvalnica za 10. davanje"
        (str "Čeka uručenje: Bedž za 1. davanje, Bedž za 5. davanje, "
             "Zahvalnica za 10. davanje")
        "Sledeća nagrada: Zahvalnica za 20. davanje"
        "Donacija do sledeće nagrade: 8"
        "Poslednja donacija: 2026-10-15"
        "Sledeća donacija od: 2027-01-15"
        "Telefon: +381641234567"
        "Email: -"]))

(fact "show command shows the donor with the id"
  (core/run "donors.csv" ["show" "1"]) => nil
  (provided
    (core/show "donors.csv" core/handed-file 1) => nil))

(fact "show says when there is no donor or no id"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/show file (temp-file) 99)))
    => ["Ne postoji donor sa ID 99"]
    (str/split-lines (with-out-str (core/run file ["show"])))
    => ["Upotreba: lein run show <id>"]))

(fact "history command shows one donor or all of them"
  (core/run "donors.csv" ["history" "1"]) => nil
  (provided
    (core/show-history "donors.csv" core/history-file 1) => nil)
  (core/run "donors.csv" ["history"]) => nil
  (provided
    (core/list-history "donors.csv" core/history-file) => nil)
  (str/split-lines (with-out-str (core/run "donors.csv" ["history" "abc"])))
  => ["Upotreba: lein run history [id]"])

(fact "list-history shows every date and how many are missing"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file [(assoc marko :last-donation #inst "2026-10-15")
                            (assoc jelena :donations 2)])
    (spit history-file (rows "2,2026-06-10" "1,2026-03-01" "2,2026-01-05"))
    (str/split-lines (with-out-str (core/list-history file history-file)))
    => ["1 Marko Petrovic, ukupno davanja: 12"
        "  2026-03-01"
        "  2026-10-15"
        "  Broj davanja bez upisanog datuma: 10"
        "2 Jelena Nikolic, ukupno davanja: 2"
        "  1. davanje: 2026-01-05"
        "  2. davanje: 2026-06-10"]
    (spit history-file "abc")
    (str/split-lines (with-out-str (core/list-history file history-file)))
    => ["Fajl istorije davanja ima neispravne redove, istorija nije prikazana"]))

(fact "show-history says why there is no history"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/show-history file history-file 99)))
    => ["Ne postoji donor sa ID 99"]
    (spit history-file "abc")
    (str/split-lines (with-out-str (core/show-history file history-file 2)))
    => ["Fajl istorije davanja ima neispravne redove, istorija nije prikazana"]))

(fact "past command takes one or more dates"
  (core/run "donors.csv" ["past" "1" "2020-03-01" "2020-09-01"]) => nil
  (provided
    (core/past! "donors.csv" core/history-file 1
                [#inst "2020-03-01" #inst "2020-09-01"]) => nil)
  (str/split-lines (with-out-str (core/run "donors.csv" ["past" "1"])))
  => ["Upotreba: lein run past <id> <datum GGGG-MM-DD> [još datuma]"])

(fact "past! fills in the missing dates without changing the total"
  (let [file (temp-file)
        history-file (temp-file)]
    (csv/save-donors! file [(assoc jelena :last-donation #inst "2026-06-10")])
    (str/split-lines (with-out-str
                       (core/past! file history-file 2 [#inst "2025-03-01"])))
    => ["2 Jelena Nikolic, ukupno davanja: 3"
        "  2025-03-01"
        "  2026-06-10"
        "  Broj davanja bez upisanog datuma: 1"]
    (slurp history-file) => (rows "2,2026-06-10" "2,2025-03-01")
    (registry/load-donors file)
    => [(assoc jelena :last-donation #inst "2026-06-10")]))

(fact "past! raises the total when there are more dates than donations"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc jelena :donations 0)])
    (with-out-str (core/past! file (temp-file) 2
                              [#inst "2025-09-01" #inst "2025-03-01"]))
    (registry/load-donors file)
    => [(assoc jelena :donations 2 :last-donation #inst "2025-09-01")]))

(fact "past! saves nothing when one date is wrong"
  (let [file (temp-file)
        history-file (temp-file)
        problem (fn [& dates]
                  (first (str/split-lines
                          (with-out-str
                            (core/past! file history-file 2 dates)))))]
    (csv/save-donors! file [jelena])
    (spit history-file "2,2025-03-01")
    (problem #inst "2024-01-01" "abc")
    => (str "Ranija davanja nisu upisana: "
            "datum mora biti GGGG-MM-DD i ne u budućnosti, a ne abc")
    (problem #inst "2999-01-01")
    => (str "Ranija davanja nisu upisana: "
            "datum mora biti GGGG-MM-DD i ne u budućnosti, a ne 2999-01-01")
    (problem #inst "2025-03-01")
    => "Ranija davanja nisu upisana: davanje 2025-03-01 je već upisano"
    (problem #inst "2015-01-01")
    => (str "Ranija davanja nisu upisana: "
            "donor 2015-01-01 nije imao od 18 do 65 godina")
    (problem #inst "2024-11-02")
    => (str "Ranija davanja nisu upisana: "
            "2024-11-02 je preblizu davanju 2025-03-01")
    (problem #inst "2024-01-01" #inst "2024-02-01")
    => (str "Ranija davanja nisu upisana: "
            "2024-02-01 je preblizu davanju 2024-01-01")
    (slurp history-file) => "2,2025-03-01"
    (registry/load-donors file) => [jelena]))

(fact "past! changes nothing without a donor or with bad files"
  (let [file (temp-file)
        history-file (temp-file)
        answer (fn [id]
                 (str/split-lines
                  (with-out-str
                    (core/past! file history-file id [#inst "2025-03-01"]))))]
    (csv/save-donors! file donors)
    (answer 99) => ["Ne postoji donor sa ID 99"]
    (spit history-file "abc")
    (answer 1) => [(str "Fajl istorije davanja ima neispravne redove, "
                        "ranija davanja nisu upisana")]
    (slurp history-file) => "abc"
    (spit file (rows marko-row bad-row))
    (answer 1) => ["Fajl ima neispravne redove, ranija davanja nisu upisana"]
    (slurp file) => (rows marko-row bad-row)))

(fact "waiting-text lists only rewards that are not handed over"
  (core/waiting-text [] (assoc marko :donations 0)) => nil
  (core/waiting-text [{:donor-id 1 :donations 1 :date #inst "2026-03-01"}]
                     (assoc marko :donations 5))
  => "Bedž za 5. davanje"
  (core/waiting-text [{:donor-id 2 :donations 1 :date #inst "2026-03-01"}]
                     jelena)
  => nil)

(fact "waiting-text does not guess when the file has bad rows"
  (core/waiting-text nil marko)
  => "nepoznato, fajl uručenih nagrada ima neispravne redove")

(fact "hand command hands over a reward today or on the given date"
  (core/run "donors.csv" ["hand" "1" "5"]) => nil
  (provided
    (dates/now) => #inst "2026-12-21T10:00:00Z"
    (core/hand! "donors.csv" core/handed-file 1 5 #inst "2026-12-21") => nil)
  (core/run "donors.csv" ["hand" "1" "5" "2019-05-10"]) => nil
  (provided
    (core/hand! "donors.csv" core/handed-file 1 5 #inst "2019-05-10") => nil))

(fact "hand without an id and a number prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["hand" "1"])))
  => ["Upotreba: lein run hand <id> <broj-donacija> [datum GGGG-MM-DD]"]
  (str/split-lines (with-out-str (core/run "donors.csv" ["hand" "a" "5"])))
  => ["Upotreba: lein run hand <id> <broj-donacija> [datum GGGG-MM-DD]"])

(fact "hand! says what was handed over and saves the date"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/hand! file handed-file 1 5 today)))
    => ["Uručena nagrada za Marko Petrovic: Bedž za 5. davanje"]
    (handed/read-records handed-file)
    => [{:donor-id 1 :donations 5 :date today}]))

(fact "hand! explains a bad date"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/hand! file handed-file 1 1 "abc")))
    => [(str "Uručenje nije upisano: "
             "datum mora biti GGGG-MM-DD i ne u budućnosti")]
    (str/split-lines (with-out-str
                       (core/hand! file handed-file 1 1 #inst "2999-01-01")))
    => [(str "Uručenje nije upisano: "
             "datum mora biti GGGG-MM-DD i ne u budućnosti")]
    (slurp handed-file) => ""))

(fact "waiting command lists the rewards that are not handed over"
  (core/run "donors.csv" ["waiting"]) => nil
  (provided
    (core/list-waiting "donors.csv" core/handed-file) => nil))

(fact "list-waiting separates badges from thank-you notes and plaques"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (spit handed-file (rows "1,1,2026-03-01" "4,1,2019-05-10" "4,5,2020-05-10"))
    (str/split-lines (with-out-str (core/list-waiting file handed-file)))
    => ["Bedževi za uručenje na akciji:"
        "  1 Marko Petrovic: Bedž za 5. davanje"
        "  2 Jelena Nikolic: Bedž za 1. davanje"
        "  3 Stefan Jovanovic: Bedž za 1. davanje, Bedž za 5. davanje"
        "Zahvalnice i plakete za uručenje na svečanosti:"
        "  1 Marko Petrovic: Zahvalnica za 10. davanje"
        (str "  3 Stefan Jovanovic: Zahvalnica za 10. davanje, "
             "Zahvalnica za 20. davanje")
        (str "  4 Ana Ilic: Zahvalnica za 10. davanje, "
             "Zahvalnica za 20. davanje, Plaketa za 35. davanje, "
             "Plaketa za 50. davanje")]))

(fact "list-waiting says when every reward is handed over"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file [jelena])
    (spit handed-file "2,1,2026-03-01")
    (str/split-lines (with-out-str (core/list-waiting file handed-file)))
    => ["Sve nagrade su uručene"]))

(fact "list-waiting warns about bad rows in both files"
  (let [file (temp-file)
        handed-file (temp-file)]
    (spit file (rows jelena-row bad-row))
    (str/split-lines (with-out-str (core/list-waiting file handed-file)))
    => ["Bedževi za uručenje na akciji:"
        "  2 Jelena Nikolic: Bedž za 1. davanje"
        "Upozorenje: neispravni redovi u fajlu nisu prikazani (1)"]
    (spit handed-file "abc")
    (str/split-lines (with-out-str (core/list-waiting file handed-file)))
    => ["Fajl uručenih nagrada ima neispravne redove, spisak nije prikazan"]))

(fact "hand! says why the reward was not handed over"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (spit handed-file "1,1,2026-03-01")
    (str/split-lines (with-out-str (core/hand! file handed-file 1 1 today)))
    => ["Uručenje nije upisano: nagrada je već uručena 2026-03-01"]
    (str/split-lines (with-out-str (core/hand! file handed-file 1 20 today)))
    => [(str "Uručenje nije upisano: nagrada nije dobijena, "
             "donor ima 12 od 20 davanja")]
    (str/split-lines (with-out-str (core/hand! file handed-file 1 7 today)))
    => [(str "Uručenje nije upisano: za 7. davanje ne postoji nagrada, "
             "samo za 1, 5, 10, 20, 35, 50, 75, 100")]
    (str/split-lines (with-out-str (core/hand! file handed-file 99 1 today)))
    => ["Ne postoji donor sa ID 99"]
    (slurp handed-file) => "1,1,2026-03-01"))

(fact "hand! warns when the file with handed over rewards has bad rows"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (spit handed-file "abc")
    (str/split-lines (with-out-str (core/hand! file handed-file 1 1 today)))
    => ["Fajl uručenih nagrada ima neispravne redove, uručenje nije upisano"]
    (slurp handed-file) => "abc"))
