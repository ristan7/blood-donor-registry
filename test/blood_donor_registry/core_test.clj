(ns blood-donor-registry.core-test
  (:require [blood-donor-registry.core :as core]
            [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.handed :as handed]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.test-data :refer [bad-row donors jelena
                                                    jelena-row marko
                                                    marko-row mila-fields
                                                    rows temp-file]]
            [clojure.string :as str]
            [midje.sweet :refer [=> fact provided]]))

(defn donated-on [file id]
  (with-out-str (core/donate! file id))
  (:last-donation (registry/find-donor (registry/load-donors file) id)))

(def help-lines
  ["Komande:"
   "  lein run"
   "  lein run show <id>"
   "  lein run donate <id>"
   "  lein run hand <id> <broj-donacija>"
   (str "  lein run add <ime> <prezime> <pol M/Z> "
        "<rođen GGGG-MM-DD> <krvna-grupa> [telefon] [email]")
   "  lein run contact <id> <telefon ili email>"
   "  lein run help"])

(fact "main runs with the donors file"
  (core/-main "donate" "2") => nil
  (provided
    (core/run core/donors-file ["donate" "2"]) => nil))

(fact "donor->line shows the donor and the reward"
  (core/donor->line marko)
  => "1 Marko Petrovic M A+ 12 Zahvalnica za 10. davanje"
  (core/donor->line (assoc jelena :donations 0)) => "2 Jelena Nikolic Z 0- 0")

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

(fact "run reads the file only once"
  (let [file (temp-file)]
    (str/split-lines (with-out-str (core/run file [])))
    => ["2 Jelena Nikolic Z 0- 3 Bedž za 1. davanje"]
    (provided
      (slurp file) => "2,Jelena,Nikolic,Z,1998-11-02,0-,3" :times 1)))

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
    => ["Upisana donacija za Jelena Nikolic - ukupno 4"
        "Do nagrade Bedž za 5. davanje: još 1"
        "Princip Crvenog krsta: Nezavisnost"]))

(fact "donate! congratulates on the donation that earns a reward"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc marko :donations 19)])
    (str/split-lines (with-out-str (core/donate! file 1)))
    => ["Upisana donacija za Marko Petrovic - ukupno 20"
        "Čestitamo! Dobijena nagrada: Zahvalnica za 20. davanje"
        "Do nagrade Plaketa za 35. davanje: još 15"
        "Princip Crvenog krsta: Jedinstvo"]))

(fact "donate! does not congratulate twice for the same reward"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc marko :donations 20)])
    (str/split-lines (with-out-str (core/donate! file 1)))
    => ["Upisana donacija za Marko Petrovic - ukupno 21"
        "Do nagrade Plaketa za 35. davanje: još 14"
        "Princip Crvenog krsta: Univerzalnost"]))

(fact "donate! has no next reward after the last one"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc marko :donations 99)])
    (str/split-lines (with-out-str (core/donate! file 1)))
    => ["Upisana donacija za Marko Petrovic - ukupno 100"
        "Čestitamo! Dobijena nagrada: Plaketa za 100. davanje"
        "Princip Crvenog krsta: Nepristrasnost"]))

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
    => ["Upisana donacija za Jelena Nikolic - ukupno 4"
        "Do nagrade Bedž za 5. davanje: još 1"
        "Princip Crvenog krsta: Nezavisnost"]
    (provided
      (slurp file) => "2,Jelena,Nikolic,Z,1998-11-02,0-,3" :times 1)))

(fact "donate! does not record a donation that is too early"
  (let [file (temp-file)
        today (dates/today)]
    (csv/save-donors! file [(assoc jelena :last-donation today)])
    (str/split-lines (with-out-str (core/donate! file 2)))
    => [(str "Donacija nije upisana, Jelena Nikolic može ponovo "
             "da daje krv od "
             (dates/format-date (dates/add-months today 4)))]
    (:donations (first (registry/load-donors file))) => 3))

(fact "donate! says when the donor is not the right age"
  (let [file (temp-file)]
    (csv/save-donors! file [(assoc jelena :birth-date #inst "1950-01-01")])
    (str/split-lines (with-out-str (core/donate! file 2)))
    => [(str "Donacija nije upisana, Jelena Nikolic ima 76 godina, "
             "a krv daju osobe od 18 do 65 godina")]
    (provided
      (dates/now) => #inst "2026-12-21T10:00:00Z")))

(fact "donate! says when there is no donor"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/donate! file 99)))
    => ["Ne postoji donor sa ID 99"]))

(fact "donate! warns when the file has bad rows"
  (let [file (temp-file)]
    (spit file (rows marko-row bad-row))
    (str/split-lines (with-out-str (core/donate! file 1)))
    => ["Fajl ima neispravne redove, donacija nije upisana"]))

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

(fact "add command takes the phone and email too"
  (let [fields (assoc mila-fields :phone "0641234567")]
    (core/run "donors.csv" ["add" "Mila" "Savic" "Z" "2000-01-01" "0+"
                            "0641234567"]) => nil
    (provided
      (core/register! "donors.csv" fields) => nil)))

(fact "register! saves the phone and email"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (with-out-str (core/register! file (assoc mila-fields
                                              :phone "064 123 4567")))
    (:phone (registry/find-donor (registry/load-donors file) 5))
    => "+381641234567"))

(fact "register! explains a bad phone"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register!
                                    file
                                    (assoc mila-fields :phone "064"))))
    => ["Donor nije upisan: telefon nije ispravan: +38164"]))

(fact "register! says who was added"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register! file mila-fields)))
    => ["Upisan novi donor: Mila Savic, ID 5"]))

(fact "register! reads the file only once"
  (let [file (temp-file)]
    (str/split-lines (with-out-str (core/register! file mila-fields)))
    => ["Upisan novi donor: Mila Savic, ID 3"]
    (provided
      (slurp file) => (rows marko-row jelena-row)
      :times 1)))

(fact "register! says when the donor is not added"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register!
                                    file
                                    (assoc mila-fields :blood-type "X"))))
    => ["Donor nije upisan: nepoznata krvna grupa X"]))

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

(fact "register! does not let a comma break the file"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register!
                                    file
                                    (assoc mila-fields
                                           :last-name "Savic, dr"))))
    => ["Donor nije upisan: prezime je prazno ili ima zarez"]
    (registry/read-donors file) => donors))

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

(fact "hand command hands over a reward"
  (core/run "donors.csv" ["hand" "1" "5"]) => nil
  (provided
    (core/hand! "donors.csv" core/handed-file 1 5) => nil))

(fact "hand without an id and a number prints how to use it"
  (str/split-lines (with-out-str (core/run "donors.csv" ["hand" "1"])))
  => ["Upotreba: lein run hand <id> <broj-donacija>"]
  (str/split-lines (with-out-str (core/run "donors.csv" ["hand" "a" "5"])))
  => ["Upotreba: lein run hand <id> <broj-donacija>"])

(fact "hand! says what was handed over and saves today"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/hand! file handed-file 1 5)))
    => ["Uručena nagrada za Marko Petrovic: Bedž za 5. davanje"]
    (handed/read-records handed-file)
    => [{:donor-id 1 :donations 5 :date (dates/today)}]))

(fact "hand! says why the reward was not handed over"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (spit handed-file "1,1,2026-03-01")
    (str/split-lines (with-out-str (core/hand! file handed-file 1 1)))
    => ["Uručenje nije upisano: nagrada je već uručena 2026-03-01"]
    (str/split-lines (with-out-str (core/hand! file handed-file 1 20)))
    => [(str "Uručenje nije upisano: nagrada nije dobijena, "
             "donor ima 12 od 20 davanja")]
    (str/split-lines (with-out-str (core/hand! file handed-file 1 7)))
    => [(str "Uručenje nije upisano: za 7. davanje ne postoji nagrada, "
             "samo za 1, 5, 10, 20, 35, 50, 75, 100")]
    (str/split-lines (with-out-str (core/hand! file handed-file 99 1)))
    => ["Ne postoji donor sa ID 99"]
    (slurp handed-file) => "1,1,2026-03-01"))

(fact "hand! warns when the file with handed over rewards has bad rows"
  (let [file (temp-file)
        handed-file (temp-file)]
    (csv/save-donors! file donors)
    (spit handed-file "abc")
    (str/split-lines (with-out-str (core/hand! file handed-file 1 1)))
    => ["Fajl uručenih nagrada ima neispravne redove, uručenje nije upisano"]
    (slurp handed-file) => "abc"))

(fact "register! explains a bad birth date"
  (let [file (temp-file)]
    (csv/save-donors! file donors)
    (str/split-lines (with-out-str (core/register!
                                    file
                                    (assoc mila-fields
                                           :birth-date "1.1.2000."))))
    => [(str "Donor nije upisan: datum rođenja mora biti GGGG-MM-DD "
             "i ne u budućnosti")]))
