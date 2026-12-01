(ns aoc.d01
  (:require
   [aoc.file-util :as f]
   [clojure.string :as str]))

(def input (map read-string (-> (f/read-file "d01.txt")
                                (str/split-lines))))

(defn op-frequent-n [n items op]
  (->> items
    frequencies
    (sort-by val)
    (op n)
    (map first)))

(defn solve [input]
  (mapv #(apply * (op-frequent-n 3 input %)) [take-last take])
  )

(defn part-1 [input] (first (solve input)))

(defn part-2 [input] (second (solve input)))

(comment
  (part-1 input)
  (part-2 input))
