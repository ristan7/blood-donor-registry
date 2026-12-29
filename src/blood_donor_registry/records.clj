   (ns blood-donor-registry.records
  (:require [blood-donor-registry.csv :as csv]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn parse-records
  "Nil when the text has bad rows."
  [text ks append]
  (let [rows (csv/parse text)
        records (reduce append [] (map #(csv/row->map ks %) rows))]
    (when (= (count rows) (count records))
      records)))

(defn read-records
  "The file appears with the first saved record."
  [file ks append]
  (if (.exists (io/file file))
    (parse-records (slurp file) ks append)
    []))

(defn save-records! [file ks records]
  (spit file (str/join "\n" (map #(csv/map->csv-row ks %) records))))
