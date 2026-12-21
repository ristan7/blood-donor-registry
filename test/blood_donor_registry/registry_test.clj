(ns blood-donor-registry.registry-test
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [blood-donor-registry.registry :as registry]
            [blood-donor-registry.test-data :refer [ana bad-row donors jelena
                                                    jelena-row marko
                                                    marko-row mila-fields
                                                    rows stefan temp-file]]
            [midje.sweet :refer [=> contains fact facts just provided]]))

(defn valid? [donor]
  (registry/valid-donor? registry/donor-validations donor))

(facts "about loading donors from a file"
  (fact "load-donors reads and converts every line of the file"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (rows marko-row jelena-row)))

  (fact "load-donors skips rows that are not valid donors"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,M,1990-05-14,A+,12\n"
                                   "5,Mila,Savic,Z,2000-01-01,X+,4\n"
                                   "\n"
                                   "6,Ivan,Ivic,M,1995-06-06,B-,abc\n"
                                   "7,Nina\n"
                                   "2,Jelena,Nikolic,Z,1998-11-02,0-,3")))

  (fact "load-donors keeps only the first row for a repeated id"
    (registry/load-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,M,1990-05-14,A+,12\n"
                                   "2,Jelena,Nikolic,Z,1998-11-02,0-,3\n"
                                   "1,Mila,Savic,Z,2000-01-01,0+,4")))

  (fact "load-donors skips a row with a bad date"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str "1,Marko,Petrovic,M,1990-05-14,A+,12,abc\n"
                                   "2,Jelena,Nikolic,Z,1998-11-02,0-,3")))

  (fact "load-donors skips a row with a day that does not exist"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str marko-row ",2026-13-45\n"
                                   "2,Jelena,Nikolic,Z,1998-11-02,0-,3")))

  (fact "load-donors skips a row with a date in the future"
    (registry/load-donors "donors.csv") => [jelena]
    (provided
      (slurp "donors.csv") => (str marko-row ",2030-05-01\n"
                                   "2,Jelena,Nikolic,Z,1998-11-02,0-,3")))

  (fact "read-donors gives all donors from a good file"
    (registry/read-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (rows marko-row jelena-row)))

  (fact "read-donors does not mind a blank line"
    (registry/read-donors "donors.csv") => [marko jelena]
    (provided
      (slurp "donors.csv") => (rows marko-row "" jelena-row)))

  (fact "read-donors gives nil when a row is bad"
    (registry/read-donors "donors.csv") => nil
    (provided
      (slurp "donors.csv") => (rows marko-row bad-row))))

(facts "about donor validation"
  (fact "a complete donor is valid"
    (valid? marko) => true)

  (fact "gender has to be M or Z"
    (valid? (assoc marko :gender "Z")) => true
    (valid? (assoc marko :gender "X")) => false
    (valid? (dissoc marko :gender)) => false)

  (fact "birth date is required and cannot be after today"
    (valid? (dissoc marko :birth-date)) => false
    (valid? (assoc marko :birth-date "1990-05-14")) => false
    (valid? (assoc marko :birth-date #inst "2026-12-16")) => false
    (provided
      (dates/today) => #inst "2026-12-15"))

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
  (let [mila (assoc mila-fields :id 5 :donations 0)]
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
      (registry/add-donor donors mila-fields)
      => [marko jelena stefan ana mila])

    (fact "add-donor gives nil when the donor is not valid"
      (registry/add-donor donors (assoc mila-fields :blood-type "X")) => nil
      (registry/add-donor donors (assoc mila-fields :first-name "")) => nil
      (registry/add-donor donors (assoc mila-fields :gender "X")) => nil
      (registry/add-donor donors (dissoc mila-fields :birth-date)) => nil)

    (fact "find-person finds the same name and birth date"
      (registry/find-person donors (assoc marko :first-name "MARKO")) => marko
      (registry/find-person donors mila) => nil
      (registry/find-person donors (assoc marko :birth-date #inst "1991-01-01"))
      => nil)

    (fact "new-donor cleans the phone and email"
      (let [donor (registry/new-donor donors
                                      (assoc mila-fields
                                             :phone "064 123-4567"
                                             :email " Mila@Example.com "))]
        (:phone donor) => "+381641234567"
        (:email donor) => "mila@example.com"))

    (fact "add-donor gives nil for a bad phone or email"
      (registry/add-donor donors (assoc mila-fields :phone "123")) => nil
      (registry/add-donor donors (assoc mila-fields :email "mila@")) => nil)

    (fact "add-donor gives nil for a person already in the registry"
      (registry/add-donor donors (assoc (dissoc marko :id :donations)
                                        :first-name " marko"
                                        :last-name "PETROVIC"))
      => nil)

    (fact "same name with another birth date is a new person"
      (count (registry/add-donor donors (assoc (dissoc marko :id :donations)
                                               :birth-date #inst "2001-02-03")))
      => 5)

    (fact "new-donor cleans what the volunteer typed"
      (registry/new-donor donors (assoc mila-fields
                                        :first-name "  Mila "
                                        :last-name " Savic"
                                        :gender "z"
                                        :blood-type "0+"))
      => mila
      (:blood-type (registry/new-donor donors (assoc mila-fields
                                                     :blood-type "ab-")))
      => "AB-")

    (fact "add-donor! saves the new donor to the file"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/add-donor! file mila-fields)
        (registry/load-donors file) => [marko jelena stefan ana mila]))

    (fact "add-donor! gives nil when the donor is not valid"
      (let [file (temp-file)]
        (csv/save-donors! file donors)
        (registry/add-donor! file (assoc mila-fields :blood-type "X")) => nil
        (registry/load-donors file) => donors))

    (fact "add-donor! adds the first donor to an empty file"
      (let [file (temp-file)]
        (registry/add-donor! file mila-fields)
        (registry/load-donors file) => [(assoc mila :id 1)]))

    (fact "add-donor! does not touch a file with bad rows"
      (let [file (temp-file)]
        (spit file (rows marko-row bad-row))
        (registry/add-donor! file mila-fields) => nil
        (slurp file) => (rows marko-row bad-row)))))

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

    (fact "donation of a too young donor gives nil"
      (let [young (assoc jelena :birth-date #inst "2010-01-01")]
        (registry/record-donation [young] 2 today) => nil))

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
        (spit file (rows marko-row bad-row))
        (registry/record-donation! file 1 today) => nil
        (slurp file) => (rows marko-row bad-row)))

    (fact "row with a bad date is not deleted when recording a donation"
      (let [file (temp-file)]
        (spit file (rows (str marko-row ",abc") jelena-row))
        (registry/record-donation! file 2 today) => nil
        (slurp file) => (rows (str marko-row ",abc") jelena-row)))))

(facts "about contacts"
  (fact "clean-phone writes every number the same way"
    (registry/clean-phone "064/123-4567") => "+381641234567"
    (registry/clean-phone "064 123 45 67") => "+381641234567"
    (registry/clean-phone "00381641234567") => "+381641234567"
    (registry/clean-phone "+381 11 1234567") => "+381111234567"
    (registry/clean-phone nil) => nil)

  (fact "phone? wants a Serbian number"
    (registry/phone? "+381641234567") => true
    (registry/phone? "+38164123456") => true
    (registry/phone? "+3816412") => false
    (registry/phone? "0641234567") => false
    (registry/phone? "+381abc12345") => false)

  (fact "email? wants a name, @ and a domain"
    (registry/email? "mila@example.com") => true
    (registry/email? "mila@") => false
    (registry/email? "mila example.com") => false
    (registry/email? "mila@example") => false
    (registry/email? "mi,la@example.com") => false)

  (fact "phone and email are optional"
    (valid? marko) => true
    (valid? (assoc marko :phone "+381641234567" :email "m@example.com"))
    => true
    (valid? (assoc marko :phone "064")) => false
    (valid? (assoc marko :email "abc")) => false)

  (fact "contact-key tells email from phone"
    (registry/contact-key "mila@example.com") => :email
    (registry/contact-key "0641234567") => :phone)

  (fact "set-contact saves a clean phone or email"
    (registry/set-contact donors 1 "064 123 4567")
    => [(assoc marko :phone "+381641234567") jelena stefan ana]
    (registry/set-contact donors 2 "Jelena@Example.com")
    => [marko (assoc jelena :email "jelena@example.com") stefan ana])

  (fact "set-contact gives nil for an unknown id or a bad contact"
    (registry/set-contact donors 99 "0641234567") => nil
    (registry/set-contact donors 1 "064") => nil
    (registry/set-contact donors 1 "marko@") => nil)

  (fact "set-contact! saves the contact to the file"
    (let [file (temp-file)]
      (csv/save-donors! file donors)
      (registry/set-contact! file 1 "0641234567")
      (:phone (registry/find-donor (registry/load-donors file) 1))
      => "+381641234567"))

  (fact "set-contact! leaves the file as it was for a bad contact"
    (let [file (temp-file)]
      (csv/save-donors! file donors)
      (registry/set-contact! file 1 "064") => nil
      (registry/load-donors file) => donors)))

(facts "about when a donor can donate"
  (fact "a donor without a date can donate"
    (registry/donor-can-donate? jelena #inst "2026-03-01") => true)

  (fact "men wait 3 months and women 4"
    (let [day #inst "2026-01-15"]
      (registry/next-donation-date (assoc marko :last-donation day))
      => #inst "2026-04-15"
      (registry/next-donation-date (assoc jelena :last-donation day))
      => #inst "2026-05-15"))

  (fact "next-donation-date is nil without a donation"
    (registry/next-donation-date jelena) => nil)

  (fact "a woman can donate again after 4 months"
    (let [jelena (assoc jelena :last-donation #inst "2026-01-01")]
      (registry/donor-can-donate? jelena #inst "2026-04-30") => false
      (registry/donor-can-donate? jelena #inst "2026-05-01") => true))

  (fact "a man can donate again after 3 months"
    (let [marko (assoc marko :last-donation #inst "2026-01-01")]
      (registry/donor-can-donate? marko #inst "2026-03-31") => false
      (registry/donor-can-donate? marko #inst "2026-04-01") => true))

  (fact "right-age? allows donors from 18 to 65"
    (let [young (assoc jelena :birth-date #inst "2008-12-21")
          old (assoc jelena :birth-date #inst "1960-12-21")]
      (registry/right-age? young #inst "2026-12-20") => false
      (registry/right-age? young #inst "2026-12-21") => true
      (registry/right-age? old #inst "2026-12-20") => true
      (registry/right-age? old #inst "2026-12-21") => false))

  (fact "donor-can-donate? looks at the age"
    (let [old (assoc jelena :birth-date #inst "1950-01-01")]
      (registry/donor-can-donate? old #inst "2026-12-21") => false)))
