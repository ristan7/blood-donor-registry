(ns blood-donor-registry.donor
  (:require [blood-donor-registry.dates :as dates]
            [clojure.spec.alpha :as s]
            [clojure.string :as str])
  (:import [java.util Date]))

(def blood-types #{"0+" "0-" "A+" "A-" "B+" "B-" "AB+" "AB-"})

(def genders #{"M" "Z"})

(defn person-name?
  "A comma or a new line would break the CSV row."
  [x]
  (and (string? x)
       (not (str/blank? x))
       (not (re-find #"[,\r\n]" x))))

(defn not-future? [^Date date]
  (not (.after date (dates/today))))

(defn past-date? [x]
  (and (instance? Date x) (not-future? x)))

(defn phone? [x]
  (and (string? x)
       (boolean (re-matches #"\+381[1-9]\d{7,8}" x))))

(defn email? [x]
  (and (string? x)
       (boolean (re-matches #"[^@\s,]+@[^@\s,]+\.[^@\s,]+" x))))

(s/def ::id pos-int?)
(s/def ::first-name person-name?)
(s/def ::last-name person-name?)
(s/def ::gender genders)
(s/def ::birth-date past-date?)
(s/def ::blood-type blood-types)
(s/def ::donations nat-int?)
(s/def ::last-donation past-date?)
(s/def ::phone phone?)
(s/def ::email email?)

(s/def ::donor
  (s/keys :req-un [::id ::first-name ::last-name ::gender ::birth-date
                   ::blood-type ::donations]
          :opt-un [::last-donation ::phone ::email]))

(defn valid-donor? [donor]
  (s/valid? ::donor donor))

(defn spec->key [spec]
  (keyword (name spec)))

(defn invalid-keys
  "In the order of the ::donor spec."
  [donor]
  (let [{:keys [req-un opt-un]} (apply hash-map (rest (s/form ::donor)))
        present (filter #(contains? donor (spec->key %)) opt-un)]
    (->> (concat req-un present)
         (remove #(s/valid? % (get donor (spec->key %))))
         (map spec->key))))
