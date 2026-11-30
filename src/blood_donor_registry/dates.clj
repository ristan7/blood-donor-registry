(ns blood-donor-registry.dates
  (:import [java.text SimpleDateFormat]
           [java.util Date TimeZone]))

(def ^SimpleDateFormat date-format
  (doto (SimpleDateFormat. "yyyy-MM-dd")
    (.setTimeZone (TimeZone/getTimeZone "UTC"))))

(defn parse-date [s]
  (when (re-find #"^\d{4}-\d{2}-\d{2}$" s)
    (.parse date-format s)))

(defn format-date [^Date date]
  (.format date-format date))

(def days-between-donations 90)

(def day-millis (* 24 60 60 1000))

(defn next-donation-date [^Date last-donation]
  (Date. (long (+ (.getTime last-donation)
                  (* days-between-donations day-millis)))))

(defn can-donate? [last-donation ^Date today]
  (not (.before today (next-donation-date last-donation))))
