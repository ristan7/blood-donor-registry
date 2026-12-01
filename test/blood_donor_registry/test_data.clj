(ns blood-donor-registry.test-data)

(def marko {:id         1
            :first-name "Marko"
            :last-name  "Petrovic"
            :blood-type "A+"
            :donations  12})

(def jelena {:id         2
             :first-name "Jelena"
             :last-name  "Nikolic"
             :blood-type "0-"
             :donations  3})

(def stefan {:id         3
             :first-name "Stefan"
             :last-name  "Jovanovic"
             :blood-type "B+"
             :donations  27})

(def ana {:id         4
          :first-name "Ana"
          :last-name  "Ilic"
          :blood-type "AB+"
          :donations  51})

(def donors [marko jelena stefan ana])

(defn temp-file []
  (let [file (java.io.File/createTempFile "donors" ".csv")]
    (.deleteOnExit file)
    file))
