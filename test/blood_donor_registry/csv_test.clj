(ns blood-donor-registry.csv-test
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.test-data :refer [jelena jelena-row marko
                                                    marko-row rows]]
            [midje.sweet :refer [=> fact facts provided]]))

(facts "about reading CSV"
  (fact "convert parses numeric fields and keeps text fields"
    (csv/convert :id "7") => 7
    (csv/convert :donations "12") => 12
    (csv/convert :first-name "Marko") => "Marko")

  (fact "parse splits text into rows of columns"
    (csv/parse "1,Marko\n2,Jelena") => [["1" "Marko"] ["2" "Jelena"]])

  (fact "parse skips blank lines"
    (csv/parse "1,Marko\n\n   \n2,Jelena") => [["1" "Marko"] ["2" "Jelena"]]
    (csv/parse "") => empty?)

  (fact "row->donor builds a donor map"
    (csv/row->donor ["1" "Marko" "Petrovic" "M" "1990-05-14" "A+" "12"])
    => marko)

  (fact "row->donor reads the last donation date"
    (csv/row->donor
     ["1" "Marko" "Petrovic" "M" "1990-05-14" "A+" "12" "2026-01-01"])
    => (assoc marko :last-donation #inst "2026-01-01")))

(facts "about writing CSV"
  (fact "one donor becomes one CSV line, empty date at the end"
    (csv/donor->csv-row marko) => "1,Marko,Petrovic,M,1990-05-14,A+,12,")

  (fact "the last donation date is written as text"
    (csv/donor->csv-row (assoc marko :last-donation #inst "2026-01-01"))
    => "1,Marko,Petrovic,M,1990-05-14,A+,12,2026-01-01")

  (fact "donors->csv is the inverse of parsing"
    (->> [marko jelena]
         csv/donors->csv
         csv/parse
         (map csv/row->donor)) => [marko jelena])

  (fact "save-donors! writes donors as CSV to the file"
    (let [text (rows (str marko-row ",") (str jelena-row ","))]
      (csv/save-donors! "out.csv" [marko jelena]) => nil
      (provided
        (spit "out.csv" text) => nil))))
