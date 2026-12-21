(ns blood-donor-registry.registry
  (:require [blood-donor-registry.csv :as csv]
            [blood-donor-registry.dates :as dates]
            [clojure.string :as str])
  (:import [java.util Date]))

(def blood-types #{"0+" "0-" "A+" "A-" "B+" "B-" "AB+" "AB-"})

(def genders #{"M" "Z"})

(defn non-blank-string? [s]
  (and (string? s) (not (str/blank? s))))

(defn not-future? [^Date date]
  (not (.after date (dates/today))))

(defn past-date? [x]
  (and (instance? Date x) (not-future? x)))

(defn optional [valid?]
  (fn [x]
    (or (nil? x) (valid? x))))

(defn phone? [x]
  (and (string? x)
       (boolean (re-matches #"\+381\d{8,9}" x))))

(defn email? [x]
  (and (string? x)
       (boolean (re-matches #"[^@\s,]+@[^@\s,]+\.[^@\s,]+" x))))

(def donor-validations [[:id            pos-int?]
                        [:first-name    non-blank-string?]
                        [:last-name     non-blank-string?]
                        [:gender        genders]
                        [:birth-date    past-date?]
                        [:blood-type    blood-types]
                        [:donations     nat-int?]
                        [:last-donation (optional past-date?)]
                        [:phone         (optional phone?)]
                        [:email         (optional email?)]])

(defn invalid-keys [validations donor]
  (map first (remove (fn [[k valid?]] (valid? (get donor k)))
                     validations)))

(defn valid-donor? [validations donor]
  (empty? (invalid-keys validations donor)))

(defn find-donor [donors id]
  (some #(when (= id (:id %)) %) donors))

(defn same-person? [donor other]
  (and (= (str/lower-case (:first-name donor))
          (str/lower-case (:first-name other)))
       (= (str/lower-case (:last-name donor))
          (str/lower-case (:last-name other)))
       (= (:birth-date donor) (:birth-date other))))

(defn find-person [donors donor]
  (some #(when (same-person? donor %) %) donors))

(defn append
  "Ignores an invalid donor or a taken id."
  [donors donor]
  (if (and (valid-donor? donor-validations donor)
           (nil? (find-donor donors (:id donor))))
    (conj (vec donors) donor)
    donors))

(defn next-id [donors]
  (inc (reduce max 0 (map :id donors))))

(defn clean-phone [phone]
  (when phone
    (let [digits (str/replace phone #"[\s/()-]" "")]
      (cond
        (str/starts-with? digits "00381") (str "+" (subs digits 2))
        (str/starts-with? digits "0") (str "+381" (subs digits 1))
        :else digits))))

(defn clean-email [email]
  (when email
    (str/lower-case (str/trim email))))

(defn update-if-present [m k f]
  (if (contains? m k)
    (update-in m [k] f)
    m))

(defn clean-fields [fields]
  (-> fields
      (update-in [:first-name] str/trim)
      (update-in [:last-name] str/trim)
      (update-in [:gender] str/upper-case)
      (update-in [:blood-type] str/upper-case)
      (update-if-present :phone clean-phone)
      (update-if-present :email clean-email)))

(defn contact-key [value]
  (if (str/includes? value "@")
    :email
    :phone))

(defn with-contact [donor value]
  (clean-fields (assoc donor (contact-key value) value)))

(defn new-donor [donors fields]
  (merge {:id        (next-id donors)
          :donations 0}
         (clean-fields fields)))

(defn add-donor
  "Nil for an invalid donor or one already in the registry."
  [donors fields]
  (let [donor (new-donor donors fields)]
    (when (and (valid-donor? donor-validations donor)
               (nil? (find-person donors donor)))
      (conj (vec donors) donor))))

(defn rows->donors
  "Skips invalid rows and repeated ids."
  [rows]
  (reduce append [] (map csv/row->donor rows)))

(defn read-rows [file]
  (csv/parse (slurp file)))

(defn load-donors [file]
  (rows->donors (read-rows file)))

(defn read-donors
  "Nil when the file has bad rows."
  [file]
  (let [rows (read-rows file)
        donors (rows->donors rows)]
    (when (= (count rows) (count donors))
      donors)))

(defn donors-by-blood-type [blood-type donors]
  (filter #(= blood-type (:blood-type %)) donors))

(defn top-donors [n donors]
  (take n (sort-by :donations > donors)))

(defn count-by-blood-type [donors]
  (frequencies (map :blood-type donors)))

(defn total-donations [donors]
  (reduce + (map :donations donors)))

(def months-between-donations {"M" 3
                               "Z" 4})

(def min-age 18)

(def max-age 65)

(defn next-donation-date [donor]
  (when-let [last-donation (:last-donation donor)]
    (dates/add-months last-donation
                      (get months-between-donations (:gender donor)))))

(defn waited-enough? [donor ^Date date]
  (let [next-date (next-donation-date donor)]
    (or (nil? next-date)
        (not (.before date next-date)))))

(defn age [donor date]
  (dates/full-years (:birth-date donor) date))

(defn right-age? [donor date]
  (<= min-age (age donor date) max-age))

(defn donor-can-donate? [donor date]
  (and (right-age? donor date)
       (waited-enough? donor date)))

(defn add-donation [donor date]
  (-> donor
      (update-in [:donations] inc)
      (assoc :last-donation date)))

(defn update-donor [donors id f]
  (mapv (fn [donor]
          (if (= (:id donor) id)
            (f donor)
            donor))
        donors))

(defn record-donation
  "Nil for an unknown id or a too early date."
  [donors id date]
  (when-let [found (find-donor donors id)]
    (when (donor-can-donate? found date)
      (update-donor donors id #(add-donation % date)))))

(defn set-contact
  "Nil for an unknown id or a bad contact."
  [donors id value]
  (when-let [found (find-donor donors id)]
    (when (valid-donor? donor-validations (with-contact found value))
      (update-donor donors id #(with-contact % value)))))

(defn change-file!
  "Saves only when change gives donors."
  [file change]
  (when-let [donors (read-donors file)]
    (when-let [new-donors (change donors)]
      (csv/save-donors! file new-donors)
      new-donors)))

(defn record-donation! [file id date]
  (change-file! file #(record-donation % id date)))

(defn add-donor! [file fields]
  (change-file! file #(add-donor % fields)))

(defn set-contact! [file id value]
  (change-file! file #(set-contact % id value)))
