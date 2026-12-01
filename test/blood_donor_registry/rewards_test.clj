(ns blood-donor-registry.rewards-test
  (:require [blood-donor-registry.rewards :as rewards]
            [midje.sweet :refer [=> fact facts]]))

(facts "about rewards"
  (fact "no reward below the first threshold"
    (rewards/reward-for 9) => nil
    (rewards/earned-rewards 3) => empty?)

  (fact "the threshold itself earns the reward"
    (:reward (rewards/reward-for 10)) => "Zahvalnica")

  (fact "the highest reached reward is returned"
    (:reward (rewards/reward-for 51)) => "Zlatna značka"
    (:reward (rewards/reward-for 250)) => "Povelja")

  (fact "earned-rewards lists every reached reward in order"
    (map :reward (rewards/earned-rewards 27))
    => ["Zahvalnica" "Srebrna značka"])

  (fact "donors-with-reward finds donors by their highest reward"
    (let [marko {:id 1 :donations 12}
          stefan {:id 3 :donations 27}]
      (rewards/donors-with-reward "Zahvalnica" [marko stefan]) => [marko]
      (rewards/donors-with-reward "Povelja" [marko stefan]) => empty?)))
