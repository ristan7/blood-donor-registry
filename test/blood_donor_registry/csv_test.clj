(ns blood-donor-registry.csv-test
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.test-data :refer [marko]]
            [midje.sweet :refer [=> fact facts]]))

(facts "about reading CSV"
  (fact "parse skips blank lines"
    (csv/parse "1,Marko\n\n   \n2,Jelena") => [["1" "Marko"] ["2" "Jelena"]]
    (csv/parse "") => empty?)

  (fact "row->donor reads the phone and email and leaves out empty fields"
    (csv/row->donor ["1" "Marko" "Petrovic" "M" "1990-05-14" "A+" "12" ""
                     "+381641234567" "marko@example.com"])
    => (assoc marko :phone "+381641234567" :email "marko@example.com")))

(facts "about writing CSV"
  (fact "one donor becomes one CSV line, empty fields at the end"
    (csv/donor->csv-row marko) => "1,Marko,Petrovic,M,1990-05-14,A+,12,,,")

  (fact "the last donation date is written as text"
    (csv/donor->csv-row (assoc marko :last-donation #inst "2026-01-01"))
    => "1,Marko,Petrovic,M,1990-05-14,A+,12,2026-01-01,,"))
