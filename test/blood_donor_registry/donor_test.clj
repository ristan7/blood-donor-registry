(ns blood-donor-registry.donor-test
  (:require [blood-donor-registry.dates :as dates]
            [blood-donor-registry.donor :as donor]
            [blood-donor-registry.test-data :refer [marko]]
            [midje.sweet :refer [=> fact facts provided]]))

(facts "about donor validation"
  (fact "a complete donor is valid"
    (donor/valid-donor? marko) => true)

  (fact "gender has to be M or Z"
    (donor/valid-donor? (assoc marko :gender "Z")) => true
    (donor/valid-donor? (assoc marko :gender "X")) => false
    (donor/valid-donor? (dissoc marko :gender)) => false)

  (fact "birth date is required and cannot be after today"
    (donor/valid-donor? (dissoc marko :birth-date)) => false
    (donor/valid-donor? (assoc marko :birth-date "1990-05-14")) => false
    (donor/valid-donor? (assoc marko :birth-date #inst "2026-12-16")) => false
    (provided
      (dates/today) => #inst "2026-12-15"))

  (fact "unknown blood type is rejected"
    (donor/valid-donor? (assoc marko :blood-type "C+")) => false)

  (fact "blank names are rejected"
    (donor/valid-donor? (assoc marko :first-name "  ")) => false)

  (fact "a comma or a new line in a name is rejected"
    (donor/valid-donor? (assoc marko :last-name "Petrovic, dr")) => false
    (donor/valid-donor? (assoc marko :last-name "Petro\nvic")) => false
    (donor/valid-donor? (assoc marko :last-name "Petrović-Ilić")) => true)

  (fact "negative or missing donations are rejected"
    (donor/valid-donor? (assoc marko :donations -1)) => false
    (donor/valid-donor? (dissoc marko :donations)) => false)

  (fact "id has to be a positive integer"
    (donor/valid-donor? (assoc marko :id 0)) => false
    (donor/valid-donor? (assoc marko :id nil)) => false)

  (fact "a first-time donor with zero donations is valid"
    (donor/valid-donor? (assoc marko :donations 0)) => true)

  (fact "last donation has to be a date"
    (donor/valid-donor? (assoc marko :last-donation #inst "2026-01-01")) => true
    (donor/valid-donor? (assoc marko :last-donation "2026-01-01")) => false)

  (fact "last donation cannot be after today"
    (donor/valid-donor? (assoc marko :last-donation #inst "2026-12-16"))
    => false
    (provided
      (dates/today) => #inst "2026-12-15")
    (donor/valid-donor? (assoc marko :last-donation #inst "2026-12-15")) => true
    (provided
      (dates/today) => #inst "2026-12-15"))

  (fact "invalid-keys says which data is wrong"
    (donor/invalid-keys marko) => empty?
    (donor/invalid-keys (assoc marko :blood-type "C+"))
    => [:blood-type]
    (donor/invalid-keys (assoc marko :first-name "" :blood-type "C+"))
    => [:first-name :blood-type])

  (fact "invalid-keys finds missing data and keeps the order of the spec"
    (donor/invalid-keys {:email "abc" :phone "064"})
    => [:id :first-name :last-name :gender :birth-date :blood-type
        :donations :phone :email])

  (fact "phone? wants a Serbian number"
    (donor/phone? "+381641234567") => true
    (donor/phone? "+38164123456") => true
    (donor/phone? "+3816412") => false
    (donor/phone? "+381064123456") => false
    (donor/phone? "0641234567") => false
    (donor/phone? "+381abc12345") => false)

  (fact "email? wants a name, @ and a domain"
    (donor/email? "mila@example.com") => true
    (donor/email? "mila@") => false
    (donor/email? "mila example.com") => false
    (donor/email? "mila@example") => false
    (donor/email? "mi,la@example.com") => false)

  (fact "phone and email are optional"
    (donor/valid-donor? marko) => true
    (donor/valid-donor? (assoc marko
                               :phone "+381641234567"
                               :email "m@example.com"))
    => true
    (donor/valid-donor? (assoc marko :phone "064")) => false
    (donor/valid-donor? (assoc marko :email "abc")) => false))
