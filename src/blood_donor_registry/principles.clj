(ns blood-donor-registry.principles)

(def principles ["Humanost"
                 "Nepristrasnost"
                 "Neutralnost"
                 "Nezavisnost"
                 "Dobrovoljnost"
                 "Jedinstvo"
                 "Univerzalnost"])

(defn principle-for
  "The next one on every donation."
  [donations]
  (nth principles (mod (dec donations) (count principles))))
