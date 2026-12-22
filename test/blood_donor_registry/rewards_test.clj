(ns blood-donor-registry.rewards-test
  (:require [blood-donor-registry.rewards :as rewards]
            [midje.sweet :refer [=> fact tabular]]))

(tabular
 (fact "reward-for gives the highest reached reward"
   (:reward (rewards/reward-for ?donations)) => ?reward)
 ?donations ?reward
 0          nil
 9          nil
 10         "Zahvalnica"
 24         "Zahvalnica"
 25         "Srebrna značka"
 49         "Srebrna značka"
 50         "Zlatna značka"
 74         "Zlatna značka"
 75         "Plaketa"
 99         "Plaketa"
 100        "Povelja"
 250        "Povelja")

(tabular
 (fact "new-reward is only for the donation that reaches the threshold"
   (:reward (rewards/new-reward ?donations)) => ?reward)
 ?donations ?reward
 1          nil
 9          nil
 10         "Zahvalnica"
 11         nil
 25         "Srebrna značka"
 26         nil
 50         "Zlatna značka"
 75         "Plaketa"
 100        "Povelja"
 101        nil)

(tabular
 (fact "next-reward and donations-left show what the donor can still earn"
   (:reward (rewards/next-reward ?donations)) => ?reward
   (rewards/donations-left ?donations) => ?left)
 ?donations ?reward          ?left
 0          "Zahvalnica"     10
 9          "Zahvalnica"     1
 10         "Srebrna značka" 15
 27         "Zlatna značka"  23
 74         "Plaketa"        1
 99         "Povelja"        1
 100        nil              nil
 250        nil              nil)

(tabular
 (fact "earned-rewards lists every reached reward in order"
   (map :reward (rewards/earned-rewards ?donations)) => ?rewards)
 ?donations ?rewards
 3          []
 10         ["Zahvalnica"]
 27         ["Zahvalnica" "Srebrna značka"])

(fact "donors-with-reward finds donors by their highest reward"
  (let [marko {:id 1 :donations 12}
        stefan {:id 3 :donations 27}]
    (rewards/donors-with-reward "Zahvalnica" [marko stefan]) => [marko]
    (rewards/donors-with-reward "Povelja" [marko stefan]) => empty?))
