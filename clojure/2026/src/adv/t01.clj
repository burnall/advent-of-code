(ns adv.t01
  (:require [adv.util :refer [split-lines]]))

(def input
  (->> "resources/t01.txt"
       (slurp)
       (split-lines)
       (map parse-long)))

(defn solve [rev? ns]
  (->> ns
				   (frequencies)
				   (sort-by (comp (if rev? - +) second)) 
				   (take 3)
				   (map first)
				   (apply *)
  ))

(defn f [] (solve true input))
(defn f2 [] (solve false input))