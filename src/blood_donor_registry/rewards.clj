(ns blood-donor-registry.rewards)

(def rewards [{:donations 10 :reward "Zahvalnica"}
              {:donations 25 :reward "Srebrna značka"}
              {:donations 50 :reward "Zlatna značka"}
              {:donations 75 :reward "Plaketa"}
              {:donations 100 :reward "Povelja"}])

(defn earned-rewards [donations]
  (take-while #(>= donations (:donations %)) rewards))

(defn reward-for [donations]
  (last (earned-rewards donations)))

(defn donors-with-reward
  "Matches only the highest earned reward."
  [reward-name donors]
  (filter #(= reward-name (-> % :donations reward-for :reward)) donors))
