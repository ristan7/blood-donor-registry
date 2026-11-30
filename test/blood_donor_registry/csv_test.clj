(ns blood-donor-registry.csv-test
  (:require [blood-donor-registry.csv :as csv]
            [midje.sweet :refer [=> fact facts provided]]))

(def marko {:id         1
            :first-name "Marko"
            :last-name  "Petrovic"
            :blood-type "A+"
            :donations  12})

(def jelena {:id         2
             :first-name "Jelena"
             :last-name  "Nikolic"
             :blood-type "0-"
             :donations  3})

(facts "about reading CSV"
  (fact "convert parses numeric fields and keeps text fields"
    (csv/convert :id "7") => 7
    (csv/convert :donations "12") => 12
    (csv/convert :first-name "Marko") => "Marko")

  (fact "parse splits text into rows of columns"
    (csv/parse "1,Marko\n2,Jelena") => [["1" "Marko"] ["2" "Jelena"]])

  (fact "row->donor builds a donor map"
    (csv/row->donor ["1" "Marko" "Petrovic" "A+" "12"]) => marko)

  (fact "row->donor reads the last donation date"
    (csv/row->donor ["1" "Marko" "Petrovic" "A+" "12" "2026-01-01"])
    => (assoc marko :last-donation #inst "2026-01-01")))

(facts "about writing CSV"
  (fact "one donor becomes one CSV line, empty date at the end"
    (csv/donor->csv-row marko) => "1,Marko,Petrovic,A+,12,")

  (fact "the last donation date is written as text"
    (csv/donor->csv-row (assoc marko :last-donation #inst "2026-01-01"))
    => "1,Marko,Petrovic,A+,12,2026-01-01")

  (fact "donors->csv is the inverse of parsing"
    (->> [marko jelena]
         csv/donors->csv
         csv/parse
         (map csv/row->donor)) => [marko jelena])

  (fact "save-donors! writes donors as CSV to the file"
    (csv/save-donors! "out.csv" [marko jelena]) => nil
    (provided
      (spit "out.csv" "1,Marko,Petrovic,A+,12,\n2,Jelena,Nikolic,0-,3,")
      => nil)))
