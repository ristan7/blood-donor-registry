(ns blood-donor-registry.dates-test
  (:require [blood-donor-registry.dates :as dates]
            [midje.sweet :refer [=> fact facts]]))

(facts "about donation dates"
  (fact "parse-date turns text into a date"
    (dates/parse-date "2026-01-01") => #inst "2026-01-01")

  (fact "parse-date gives nil for bad text"
    (dates/parse-date "abc") => nil
    (dates/parse-date "1.1.2026.") => nil)

  (fact "format-date turns a date into text"
    (dates/format-date #inst "2026-01-01") => "2026-01-01")

  (fact "next donation is 90 days after the last one"
    (dates/next-donation-date #inst "2026-01-01") => #inst "2026-04-01")

  (fact "can-donate? is false when it is too soon"
    (dates/can-donate? #inst "2026-01-01" #inst "2026-03-01") => false)

  (fact "can-donate? is true when enough time has passed"
    (dates/can-donate? #inst "2026-01-01" #inst "2026-04-01") => true))
