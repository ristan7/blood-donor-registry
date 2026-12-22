(ns blood-donor-registry.handed-test
  (:require [blood-donor-registry.handed :as handed]
            [blood-donor-registry.test-data :refer [jelena marko rows
                                                    temp-file]]
            [midje.sweet :refer [=> fact facts tabular]]))

(def first-badge {:donor-id  1
                  :donations 1
                  :date      #inst "2026-03-01"})

(def second-badge {:donor-id  1
                   :donations 5
                   :date      #inst "2026-06-10"})

(def first-badge-row "1,1,2026-03-01")

(def second-badge-row "1,5,2026-06-10")

(tabular
 (fact "a record needs a donor id, a real threshold and a past date"
   (handed/valid-record? (merge first-badge ?change)) => ?valid)
 ?change                      ?valid
 {}                           true
 {:donor-id 0}                false
 {:donor-id nil}              false
 {:donations 7}               false
 {:date "abc"}                false
 {:date #inst "2999-01-01"}   false)

(facts "about rewards that still wait for the donor"
  (fact "every earned reward waits when nothing is handed over"
    (map :donations (handed/waiting-rewards [] marko)) => [1 5 10])

  (fact "a handed over reward does not wait any more"
    (map :donations (handed/waiting-rewards [first-badge] marko))
    => [5 10])

  (fact "rewards of another donor do not count"
    (map :donations (handed/waiting-rewards [first-badge] jelena)) => [1]))

(facts "about handing a reward over"
  (fact "hand adds a record"
    (handed/hand [first-badge] marko 5 #inst "2026-06-10")
    => [first-badge second-badge])

  (fact "the same reward cannot be handed over twice"
    (handed/hand [first-badge] marko 1 #inst "2026-06-10") => nil)

  (fact "a reward that is not earned cannot be handed over"
    (handed/hand [] marko 20 #inst "2026-06-10") => nil)

  (fact "a number that is not a threshold is refused"
    (handed/hand [] marko 7 #inst "2026-06-10") => nil)

  (fact "a date in the future is refused"
    (handed/hand [] marko 1 #inst "2999-01-01") => nil))

(facts "about the file with handed over rewards"
  (fact "a file that does not exist yet has no records"
    (handed/read-records "resources/no-such-file.csv") => [])

  (fact "read-records reads every row"
    (let [file (temp-file)]
      (spit file (rows first-badge-row second-badge-row))
      (handed/read-records file)) => [first-badge second-badge])

  (fact "read-records gives nil for a bad, short or repeated row"
    (let [file (temp-file)]
      (spit file (rows first-badge-row "1,7,2026-06-10"))
      (handed/read-records file) => nil
      (spit file (rows first-badge-row "1"))
      (handed/read-records file) => nil
      (spit file (rows first-badge-row first-badge-row))
      (handed/read-records file) => nil))

  (fact "hand! saves the new record"
    (let [file (temp-file)]
      (spit file first-badge-row)
      (handed/hand! file marko 5 #inst "2026-06-10")
      => [first-badge second-badge]
      (slurp file) => (rows first-badge-row second-badge-row)))

  (fact "hand! leaves the file as it was when the reward is refused"
    (let [file (temp-file)]
      (spit file first-badge-row)
      (handed/hand! file marko 1 #inst "2026-06-10") => nil
      (slurp file) => first-badge-row))

  (fact "hand! leaves a file with bad rows as it was"
    (let [file (temp-file)]
      (spit file "abc")
      (handed/hand! file marko 1 #inst "2026-06-10") => nil
      (slurp file) => "abc")))
