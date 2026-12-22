(ns blood-donor-registry.generative-test
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.donor :as donor]
            [blood-donor-registry.registry :as registry]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [midje.sweet :refer [=> contains fact]])
  (:import [java.util Date]))

(def day-millis (* 24 60 60 1000))

(defn days-after-1930 [days]
  (Date. (long (+ (.getTime #inst "1930-01-01") (* days day-millis)))))

(def date-gen (gen/fmap days-after-1930 (gen/choose 0 35000)))

(def name-gen (gen/such-that donor/person-name? gen/string 100))

(def digits-gen
  (gen/let [first-digit (gen/choose 1 9)
            others (gen/vector (gen/choose 0 9) 7 8)]
    (str/join (cons first-digit others))))

(def phone-gen (gen/fmap #(str "+381" %) digits-gen))

(def email-gen
  (gen/fmap (fn [[user domain]] (str user "@" domain ".rs"))
            (gen/tuple (gen/not-empty gen/string-alphanumeric)
                       (gen/not-empty gen/string-alphanumeric))))

(def donor-gen
  (s/gen ::donor/donor {::donor/first-name    (constantly name-gen)
                        ::donor/last-name     (constantly name-gen)
                        ::donor/birth-date    (constantly date-gen)
                        ::donor/last-donation (constantly date-gen)
                        ::donor/phone         (constantly phone-gen)
                        ::donor/email         (constantly email-gen)}))

(def broken-donor-gen
  (gen/let [donor donor-gen
            k (gen/elements csv/donor-keys)
            v gen/simple-type-printable]
    (gen/elements [(assoc donor k v) (dissoc donor k)])))

(defn check [property]
  (tc/quick-check 1000 property))

(fact "any donor comes back from CSV unchanged"
  (check (prop/for-all [donors (gen/vector donor-gen 1 5)]
           (= donors
              (map csv/row->donor (csv/parse (csv/donors->csv donors))))))
  => (contains {:pass? true}))

(fact "a donor is valid exactly when no key is invalid"
  (check (prop/for-all [donor (gen/one-of [donor-gen broken-donor-gen])]
           (= (donor/valid-donor? donor)
              (empty? (donor/invalid-keys donor)))))
  => (contains {:pass? true}))

(fact "a typed phone is always saved the same way"
  (check (prop/for-all [digits digits-gen
                        prefix (gen/elements ["0" "00381" "+381"])
                        separator (gen/elements ["" " " "-" "/"])]
           (= (str "+381" digits)
              (registry/clean-phone
               (str prefix (str/join separator digits))))))
  => (contains {:pass? true}))

(fact "nobody can donate twice on the same day"
  (check (prop/for-all [donor donor-gen
                        date date-gen]
           (if-let [[donated] (registry/record-donation [donor]
                                                        (:id donor)
                                                        date)]
             (and (= (inc (:donations donor)) (:donations donated))
                  (nil? (registry/record-donation [donated]
                                                  (:id donor)
                                                  date)))
             (not (registry/donor-can-donate? donor date)))))
  => (contains {:pass? true}))
