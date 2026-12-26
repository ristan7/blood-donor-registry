(ns blood-donor-registry.principles-test
  (:require [blood-donor-registry.principles :as principles]
            [midje.sweet :refer [=> fact tabular]]))

(tabular
 (fact "principle-for starts again after the seventh principle"
   (principles/principle-for ?donations) => ?principle)
 ?donations ?principle
 1          "Humanost"
 2          "Nepristrasnost"
 7          "Univerzalnost"
 8          "Humanost"
 100        "Nepristrasnost")
