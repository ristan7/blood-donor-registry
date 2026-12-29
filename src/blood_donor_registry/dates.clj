(ns blood-donor-registry.dates
  (:import [java.text SimpleDateFormat]
           [java.util Calendar Date TimeZone]))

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

(defn belgrade-day
  "Midnight UTC of the day in Belgrade."
  [^Date instant]
  (parse-date (.format belgrade-format instant)))

(defn now []
  (Date.))

(defn today []
  (belgrade-day (now)))

(defn add-months [^Date date months]
  (let [calendar (Calendar/getInstance (TimeZone/getTimeZone "UTC"))]
    (.setTime calendar date)
    (.add calendar Calendar/MONTH months)
    (.getTime calendar)))

(defn year [date]
  (parse-long (subs (format-date date) 0 4)))

(defn full-years [birth-date ^Date date]
  (let [years (- (year date) (year birth-date))
        ^Date birthday (add-months birth-date (* 12 years))]
    (if (.after birthday date)
      (dec years)
      years)))
