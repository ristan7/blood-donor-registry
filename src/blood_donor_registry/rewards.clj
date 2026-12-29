(ns blood-donor-registry.rewards)

(def rewards
  [{:donations 1 :reward "Bedž za 1. davanje" :place :drive}
   {:donations 5 :reward "Bedž za 5. davanje" :place :drive}
   {:donations 10 :reward "Zahvalnica za 10. davanje" :place :ceremony}
   {:donations 20 :reward "Zahvalnica za 20. davanje" :place :ceremony}
   {:donations 35 :reward "Plaketa za 35. davanje" :place :ceremony}
   {:donations 50 :reward "Plaketa za 50. davanje" :place :ceremony}
   {:donations 75 :reward "Plaketa za 75. davanje" :place :ceremony}
   {:donations 100 :reward "Plaketa za 100. davanje" :place :ceremony}])

(defn earned-rewards [donations]
  (take-while #(>= donations (:donations %)) rewards))

(defn reward-for [donations]
  (last (earned-rewards donations)))

(defn new-reward
  "Nil unless this very donation reached a threshold."
  [donations]
  (first (filter #(= donations (:donations %)) rewards)))

(defn next-reward
  "Nil after the last reward."
  [donations]
  (first (drop-while #(>= donations (:donations %)) rewards)))

(defn donations-left
  "Nil after the last reward."
  [donations]
  (when-let [reward (next-reward donations)]
    (- (:donations reward) donations)))

(defn donors-with-reward
  "Matches only the highest earned reward."
  [reward-name donors]
  (filter #(= reward-name (-> % :donations reward-for :reward)) donors))
