(ns aoc.d02
  (:require
   [aoc.file-util :as f]
   [clojure.string :as str]))

(def input (f/read-file "d02.txt"))

(def waypoints (str/split "roygbv" #""))

(defn part-1 [input]
  (let [pos (atom 0)
        dist (atom 0)]
    (doseq [inst (str/split input #"")]
      (let [raw (- (.indexOf waypoints inst) @pos)
            move (if (<= raw 0) (+ raw 6) raw)]
        (reset! pos (mod (+ @pos move) 6))
        (reset! dist (+ @dist move))
        ))
    @dist
    )
  )

(defn part-2 [input]
  (let [moves (str/split input #"")]
    (:dist
     (reduce
      (fn [{:keys [pos dist avail]} _]
        (let [avail (into {} (filter (comp pos? val)) avail)
              scored (map (fn [k]
                            (let [d (- (.indexOf waypoints k) pos)]
                              [k (if (<= d 0) (+ d 6) d)]))
                          (keys avail))
              [nextmove best] (apply max-key second scored)]
          {:pos   (.indexOf waypoints nextmove)
           :dist  (+ dist best)
           :avail (update avail nextmove dec)}
          )
        )
      {:pos 0 :dist 0 :avail (frequencies moves)}
      moves)
     )
    )
  )

(comment
  (part-1 input)
  (part-2 input))
