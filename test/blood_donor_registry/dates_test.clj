(ns blood-donor-registry.dates-test
  (:require [blood-donor-registry.dates :as dates]
            [midje.sweet :refer [=> fact facts provided]]))

(facts "about donation dates"
  (fact "parse-date turns text into a date"
    (dates/parse-date "2026-01-01") => #inst "2026-01-01")

  (fact "parse-date gives nil for bad text"
    (dates/parse-date "abc") => nil
    (dates/parse-date "1.1.2026.") => nil)

  (fact "parse-date gives nil for a day that does not exist"
    (dates/parse-date "2026-13-45") => nil
    (dates/parse-date "2026-02-30") => nil
    (dates/parse-date "2026-00-10") => nil)

  (fact "parse-date knows leap years"
    (dates/parse-date "2028-02-29") => #inst "2028-02-29"
    (dates/parse-date "2026-02-29") => nil)

  (fact "belgrade-day gives the day in Belgrade without the time"
    (dates/belgrade-day #inst "2026-12-15T10:00:00Z") => #inst "2026-12-15"
    (dates/belgrade-day #inst "2026-12-15T23:30:00Z") => #inst "2026-12-16"
    (dates/belgrade-day #inst "2026-07-01T22:30:00Z") => #inst "2026-07-02")

  (fact "today is the day in Belgrade right now"
    (dates/today) => #inst "2026-12-16"
    (provided
      (dates/now) => #inst "2026-12-15T23:30:00Z"))

  (fact "format-date turns a date into text"
    (dates/format-date #inst "2026-01-01") => "2026-01-01")

  (fact "add-months moves the date by calendar months"
    (dates/add-months #inst "2026-01-15" 3) => #inst "2026-04-15"
    (dates/add-months #inst "2026-10-15" 4) => #inst "2027-02-15")

  (fact "add-months stops at the last day of a short month"
    (dates/add-months #inst "2026-11-30" 3) => #inst "2027-02-28")

  (fact "full-years counts only finished years"
    (dates/full-years #inst "2008-12-21" #inst "2026-12-20") => 17
    (dates/full-years #inst "2008-12-21" #inst "2026-12-21") => 18))
