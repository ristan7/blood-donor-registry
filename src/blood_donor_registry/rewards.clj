(ns blood-donor-registry.rewards)

(def rewards [{:donations 1 :reward "Bedž za 1. davanje"}
              {:donations 5 :reward "Bedž za 5. davanje"}
              {:donations 10 :reward "Zahvalnica za 10. davanje"}
              {:donations 20 :reward "Zahvalnica za 20. davanje"}
              {:donations 35 :reward "Plaketa za 35. davanje"}
              {:donations 50 :reward "Plaketa za 50. davanje"}
              {:donations 75 :reward "Plaketa za 75. davanje"}
              {:donations 100 :reward "Plaketa za 100. davanje"}])

(defn earned-rewards [donations]
  (take-while #(>= donations (:donations %)) rewards))

(defn reward-for [donations]
  (last (earned-rewards donations)))

(defn new-reward
  "Nil unless this very donation reached a threshold."
  [donations]
  (first (filter #(= donations (:donations %)) rewards)))

(defn next-reward [donations]
  (first (drop-while #(>= donations (:donations %)) rewards)))

(defn donations-left [donations]
  (when-let [reward (next-reward donations)]
    (- (:donations reward) donations)))

(defn donors-with-reward
  "Matches only the highest earned reward."
  [reward-name donors]
  (filter #(= reward-name (-> % :donations reward-for :reward)) donors))
