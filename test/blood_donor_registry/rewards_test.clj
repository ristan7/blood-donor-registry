(ns blood-donor-registry.rewards-test
  (:require [blood-donor-registry.rewards :as rewards]
            [midje.sweet :refer [=> fact tabular]]))

(tabular
 (fact "reward-for gives the highest reached reward"
   (:reward (rewards/reward-for ?donations)) => ?reward)
 ?donations ?reward
 0          nil
 1          "Bedž za 1. davanje"
 4          "Bedž za 1. davanje"
 5          "Bedž za 5. davanje"
 10         "Zahvalnica za 10. davanje"
 19         "Zahvalnica za 10. davanje"
 20         "Zahvalnica za 20. davanje"
 34         "Zahvalnica za 20. davanje"
 35         "Plaketa za 35. davanje"
 50         "Plaketa za 50. davanje"
 75         "Plaketa za 75. davanje"
 99         "Plaketa za 75. davanje"
 100        "Plaketa za 100. davanje")

(tabular
 (fact "new-reward is only for the donation that reaches the threshold"
   (:reward (rewards/new-reward ?donations)) => ?reward)
 ?donations ?reward
 1          "Bedž za 1. davanje"
 2          nil
 5          "Bedž za 5. davanje"
 9          nil
 10         "Zahvalnica za 10. davanje"
 11         nil
 20         "Zahvalnica za 20. davanje"
 35         "Plaketa za 35. davanje"
 50         "Plaketa za 50. davanje"
 75         "Plaketa za 75. davanje"
 100        "Plaketa za 100. davanje")

(tabular
 (fact "next-reward and donations-left show what the donor can still earn"
   (:reward (rewards/next-reward ?donations)) => ?reward
   (rewards/donations-left ?donations) => ?left)
 ?donations ?reward                     ?left
 0          "Bedž za 1. davanje"        1
 1          "Bedž za 5. davanje"        4
 9          "Zahvalnica za 10. davanje" 1
 10         "Zahvalnica za 20. davanje" 10
 27         "Plaketa za 35. davanje"    8
 99         "Plaketa za 100. davanje"   1
 100        nil                         nil)

(tabular
 (fact "earned-rewards lists every reached reward in order"
   (map :donations (rewards/earned-rewards ?donations)) => ?thresholds)
 ?donations ?thresholds
 0          []
 1          [1]
 27         [1 5 10 20]
 100        [1 5 10 20 35 50 75 100])

(fact "donors-with-reward finds donors by their highest reward"
  (let [marko {:id 1 :donations 12}
        stefan {:id 3 :donations 27}]
    (rewards/donors-with-reward "Zahvalnica za 10. davanje" [marko stefan])
    => [marko]
    (rewards/donors-with-reward "Plaketa za 100. davanje" [marko stefan])
    => empty?))
