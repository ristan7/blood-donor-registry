(ns blood-donor-registry.test-data
  (:require [clojure.string :as str]))

(def marko {:id         1
            :first-name "Marko"
            :last-name  "Petrovic"
            :gender     "M"
            :birth-date #inst "1990-05-14"
            :blood-type "A+"
            :donations  12})

(def jelena {:id         2
             :first-name "Jelena"
             :last-name  "Nikolic"
             :gender     "Z"
             :birth-date #inst "1998-11-02"
             :blood-type "0-"
             :donations  3})

(def stefan {:id         3
             :first-name "Stefan"
             :last-name  "Jovanovic"
             :gender     "M"
             :birth-date #inst "1985-03-27"
             :blood-type "B+"
             :donations  27})

(def ana {:id         4
          :first-name "Ana"
          :last-name  "Ilic"
          :gender     "Z"
          :birth-date #inst "1979-08-09"
          :blood-type "AB+"
          :donations  51})

(def donors [marko jelena stefan ana])

(def mila-fields {:first-name "Mila"
                  :last-name  "Savic"
                  :gender     "Z"
                  :birth-date #inst "2000-01-01"
                  :blood-type "0+"})

(def marko-row "1,Marko,Petrovic,M,1990-05-14,A+,12")

(def jelena-row "2,Jelena,Nikolic,Z,1998-11-02,0-,3")

(def bad-row "5,Mila,Savic,Z,2000-01-01,a+,7")

(defn rows [& lines]
  (str/join "\n" lines))

(defn temp-file []
  (let [file (java.io.File/createTempFile "donors" ".csv")]
    (.deleteOnExit file)
    file))
