(ns blood-donor-registry.history-test
  (:require [blood-donor-registry.history :as history]
            [blood-donor-registry.test-data :refer [temp-file]]
            [midje.sweet :refer [=> fact]]))

(def spring {:donor-id 1 :date #inst "2026-03-01"})

(def summer {:donor-id 1 :date #inst "2026-06-10"})

(def jelena-summer {:donor-id 2 :date #inst "2026-06-10"})

(fact "append ignores the same day twice and a bad date"
  (history/append [spring] summer) => [spring summer]
  (history/append [spring summer] jelena-summer)
  => [spring summer jelena-summer]
  (history/append [spring] spring) => [spring]
  (history/append [spring] {:donor-id 1 :date "abc"}) => [spring]
  (history/append [spring] {:donor-id 1 :date #inst "2999-01-01"})
  => [spring])

(fact "donations-of gives the donations of one donor by date"
  (history/donations-of [summer jelena-summer spring] 1) => [spring summer]
  (history/donations-of [summer] 2) => [])

(fact "a saved history loads back"
  (let [file (temp-file)]
    (history/save-history! file [spring jelena-summer])
    (slurp file) => "1,2026-03-01\n2,2026-06-10"
    (history/read-history file) => [spring jelena-summer]))
