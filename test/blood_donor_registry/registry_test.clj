(ns blood-donor-registry.registry-test
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.test-data :refer [ana donors jelena marko
                                                    stefan temp-file]]
            [midje.sweet :refer [=> contains fact facts just provided]]))

(defn valid? [donor]
  (registry/valid-donor? registry/donor-validations donor))

(facts "about loading donors from a file"
  (fact "load-donors reads and converts every line of the file"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => "1,Marko,Petrovic,A+,12\n2,Jelena,Nikolic,0-,3"))

  (fact "load-donors skips rows that are not valid donors"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,A+,12\n"
                                   "5,Mila,Savic,X+,4\n"
                                   "\n"
                                   "6,Ivan,Ivic,B-,abc\n"
                                   "7,Nina\n"
                                   "2,Jelena,Nikolic,0-,3")))

  (fact "load-donors keeps only the first row for a repeated id"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,A+,12\n"
                                   "2,Jelena,Nikolic,0-,3\n"
                                   "1,Mila,Savic,0+,4")))

  (fact "load-donors skips a row with a bad date"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,A+,12,abc\n"
                                   "2,Jelena,Nikolic,0-,3")))

  (fact "load-donors skips a row with a day that does not exist"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,A+,12,2026-13-45\n"
                                   "2,Jelena,Nikolic,0-,3")))

  (fact "load-donors skips a row with a date in the future"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,A+,12,2030-05-01\n"
                                   "2,Jelena,Nikolic,0-,3")))

  (fact "read-donors gives all donors from a good file"
    (registry/read-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => "1,Marko,Petrovic,A+,12\n2,Jelena,Nikolic,0-,3"))

  (fact "read-donors does not mind a blank line"
    (registry/read-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => "1,Marko,Petrovic,A+,12\n\n2,Jelena,Nikolic,0-,3"))

  (fact "read-donors gives nil when a row is bad"
    (registry/read-donors "donors.csv") => nil
    (provided
      (slurp "donors.csv") => "1,Marko,Petrovic,A+,12\n5,Mila,Savic,a+,7")))

(facts "about donor validation"
  (fact "a complete donor is valid"
    (valid? marko) => true)

  (fact "unknown blood type is rejected"
    (valid? (assoc marko :blood-type "C+")) => false)

  (fact "blank names are rejected"
    (valid? (assoc marko :first-name "  ")) => false)

  (fact "negative or missing donations are rejected"
    (valid? (assoc marko :donations -1)) => false
    (valid? (dissoc marko :donations)) => false)

  (fact "id has to be a positive integer"
    (valid? (assoc marko :id 0)) => false
    (valid? (assoc marko :id nil)) => false)

  (fact "a first-time donor with zero donations is valid"
    (valid? (assoc marko :donations 0)) => true)

  (fact "last donation has to be a date"
    (valid? (assoc marko :last-donation #inst "2026-01-01")) => true
    (valid? (assoc marko :last-donation "2026-01-01")) => false)

  (fact "last donation cannot be after today"
    (valid? (assoc marko :last-donation #inst "2026-12-16")) => false
    (provided
      (dates/today) => #inst "2026-12-15")
    (valid? (assoc marko :last-donation #inst "2026-12-15")) => true
    (provided
      (dates/today) => #inst "2026-12-15"))

  (fact "invalid-keys says which data is wrong"
    (registry/invalid-keys registry/donor-validations marko) => empty?
    (registry/invalid-keys registry/donor-validations
                           (assoc marko :blood-type "C+"))
    => [:blood-type]
    (registry/invalid-keys registry/donor-validations
                           (assoc marko :first-name "" :blood-type "C+"))
    => (just [:first-name :blood-type] :in-any-order)))

(facts "about appending donors"
  (let [mila {:id         5
              :first-name "Mila"
              :last-name  "Savic"
              :blood-type "0+"
              :donations  0}]
    (fact "a valid donor is appended at the end"
      (registry/append donors mila) => (just [marko jelena stefan ana mila]))

    (fact "an invalid donor is not appended"
      (registry/append donors (assoc mila :blood-type "X")) => donors)

    (fact "a donor with an existing id is not appended"
      (registry/append donors (assoc mila :id 1)) => donors)

    (fact "next-id gives the id for a new donor"
      (registry/next-id donors) => 5)

    (fact "next-id looks at the biggest id, not the count"
      (registry/next-id [marko stefan]) => 4
      (registry/next-id []) => 1)

    (fact "add-donor adds a new donor with no donations"
      (registry/add-donor donors "Mila" "Savic" "0+")
      => [marko jelena stefan ana mila])

    (fact "add-donor gives nil when the donor is not valid"
      (registry/add-donor donors "Mila" "Savic" "X") => nil
      (registry/add-donor donors "" "Savic" "0+") => nil)

    (fact "add-donor! saves the new donor to the file"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/add-donor! file "Mila" "Savic" "0+")
        (registry/load-donors file) => [marko jelena stefan ana mila]))

    (fact "add-donor! gives nil when the donor is not valid"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/add-donor! file "Mila" "Savic" "X") => nil
        (registry/load-donors file) => donors))

    (fact "add-donor! adds the first donor to an empty file"
      (let [file (temp-file)]
        (registry/add-donor! file "Mila" "Savic" "0+")
        (registry/load-donors file) => [(assoc mila :id 1)]))

    (fact "add-donor! does not touch a file with bad rows"
      (let [file (temp-file)]
        (spit file "1,Marko,Petrovic,A+,12\n5,Mila,Savic,a+,7")
        (registry/add-donor! file "Ivan" "Ivic" "B+") => nil
        (slurp file) => "1,Marko,Petrovic,A+,12\n5,Mila,Savic,a+,7"))))

(facts "about saving and loading donors"
  (fact "saved donors load back unchanged"
    (let [file (temp-file)]
      (csv/save-donors! file donors)
      (registry/load-donors file) => donors))

  (fact "a saved date loads back"
    (let [file (temp-file)
          marko (assoc marko :last-donation #inst "2026-01-01")]
      (csv/save-donors! file [marko jelena])
      (registry/load-donors file) => [marko jelena])))

(facts "about querying donors"
  (fact "find-donor returns the donor with the given id"
    (registry/find-donor donors 3) => stefan
    (registry/find-donor donors 99) => nil)

  (fact "donors-by-blood-type filters on blood type"
    (registry/donors-by-blood-type "0-" donors) => [jelena]
    (registry/donors-by-blood-type "AB-" donors) => empty?)

  (fact "top-donors returns the n donors with most donations"
    (registry/top-donors 2 donors) => [ana stefan])

  (fact "query functions compose with ->>"
    (->> (conj donors (assoc ana :id 5 :blood-type "B+" :donations 80))
         (registry/donors-by-blood-type "B+")
         (registry/top-donors 1)
         (map :id)) => [5])

  (fact "count-by-blood-type counts donors per type"
    (registry/count-by-blood-type (conj donors (assoc jelena :id 9)))
    => (contains {"0-" 2 "A+" 1}))

  (fact "total-donations sums every donation"
    (registry/total-donations donors) => 93))

(facts "about recording donations"
  (let [today #inst "2026-11-29"
        donated (assoc jelena :donations 4 :last-donation today)]
    (fact "add-donation adds one donation and the date"
      (registry/add-donation jelena today) => donated)

    (fact "donor gets one more donation"
      (registry/record-donation donors 2 today)
      => [marko donated stefan ana])

    (fact "donors stay a vector"
      (registry/record-donation donors 2 today) => vector?)

    (fact "unknown id gives nil"
      (registry/record-donation donors 99 today) => nil)

    (fact "too early donation gives nil"
      (registry/record-donation [donated] 2 #inst "2026-12-15") => nil)

    (fact "recorded donation is saved to the file"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/record-donation! file 2 today)
        (registry/find-donor (registry/load-donors file) 2) => donated))

    (fact "unknown id leaves the file as it was"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/record-donation! file 99 today)
        (registry/load-donors file) => donors))

    (fact "too early donation leaves the file as it was"
      (let [file (temp-file)]
        (csv/save-donors! file [donated])
        (registry/record-donation! file 2 #inst "2026-12-15") => nil
        (registry/load-donors file) => [donated]))

    (fact "record-donation! returns the donors it saved"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/record-donation! file 2 today) => [marko donated stefan ana]
        (registry/record-donation! file 99 today) => nil))

    (fact "bad row is not deleted when recording a donation"
      (let [file (temp-file)]
        (spit file "1,Marko,Petrovic,A+,12
5,Mila,Savic,a+,7")
        (registry/record-donation! file 1 today) => nil
        (slurp file) => "1,Marko,Petrovic,A+,12
5,Mila,Savic,a+,7"))

    (fact "row with a bad date is not deleted when recording a donation"
      (let [file (temp-file)]
        (spit file "1,Marko,Petrovic,A+,12,abc
2,Jelena,Nikolic,0-,3")
        (registry/record-donation! file 2 today) => nil
        (slurp file) => "1,Marko,Petrovic,A+,12,abc
2,Jelena,Nikolic,0-,3"))))

(facts "about when a donor can donate"
  (fact "a donor without a date can donate"
    (registry/donor-can-donate? jelena #inst "2026-03-01") => true)

  (fact "donor-can-donate? looks at the last donation"
    (let [jelena (assoc jelena :last-donation #inst "2026-01-01")]
      (registry/donor-can-donate? jelena #inst "2026-03-01") => false
      (registry/donor-can-donate? jelena #inst "2026-04-01") => true)))
