(require '[clojure.string :as str])

(defn solve [pick-fn]
  (->>
   (slurp "input/01.txt")
   str/split-lines
   (map parse-long)
   frequencies
   (sort-by val)
   (map key)
   pick-fn
   (reduce *)))

(println "Part 1:" (solve #(take-last 3 %)))
(println "Part 2:" (solve #(take 3 %)))
