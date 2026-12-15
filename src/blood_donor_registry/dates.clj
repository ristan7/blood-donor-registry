(ns blood-donor-registry.dates
  (:import [java.text SimpleDateFormat]
           [java.util Date TimeZone]))

(def ^SimpleDateFormat date-format
  (doto (SimpleDateFormat. "yyyy-MM-dd")
    (.setTimeZone (TimeZone/getTimeZone "UTC"))))

(defn format-date [^Date date]
  (.format date-format date))

(defn parse-date
  "Nil for a day that does not exist."
  [s]
  (when (re-find #"^\d{4}-\d{2}-\d{2}$" s)
    (let [date (.parse date-format s)]
      (when (= s (format-date date))
        date))))

(def ^SimpleDateFormat belgrade-format
  (doto (SimpleDateFormat. "yyyy-MM-dd")
    (.setTimeZone (TimeZone/getTimeZone "Europe/Belgrade"))))

(defn belgrade-day [^Date instant]
  (parse-date (.format belgrade-format instant)))

(defn now []
  (Date.))

(defn today []
  (belgrade-day (now)))

(def days-between-donations 90)

(def day-millis (* 24 60 60 1000))

(defn next-donation-date [^Date last-donation]
  (Date. (long (+ (.getTime last-donation)
                  (* days-between-donations day-millis)))))

(defn can-donate? [last-donation ^Date today]
  (not (.before today (next-donation-date last-donation))))
