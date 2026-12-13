(ns adv.t03
  (:require [adv.util :refer [split-lines]]))

(def input
  (->> "resources/t03.txt"
       (slurp)
       (split-lines)
       (mapv vec)))

(defn tree? [m p]
  (= \# (get-in m p)))

(defn find-trees [m]
  (for [y (range (count m))
        x (range (count (m y)))
        :when (tree? m [y x])]
    [y x]))

(defn square? [m [y1 x1] [y2 x2]]
  (and (< x1 x2)
       (= (abs (- y1 y2)) (abs (- x1 x2)))
       (tree? m [y2 x1])
       (tree? m [y1 x2])))

(defn solve [m]
  (let [trees (vec (find-trees m))
        squares (for [t (range (count trees))
                      u (range t)
                      :when (square? m (trees t) (trees u))]
                  [(trees t) (trees u)])]
    (->> squares
         (count))))

(defn square2? [m [y1 x1 :as p1] [y2 x2 :as p2]]
  (when (and ;(not= p1 p2)
             (< x1 x2)
             (<= y1 y2))
     (let [dx (- x2 x1) 
           dy (- y2 y1)]        
       (and (tree? m [(+ y2 dx) (- x2 dy)])
            (tree? m [(+ y1 dx) (- x1 dy)])))))

(defn solve2 [m]
  (let [trees (vec (find-trees m))
        squares (for [t (range (count trees))
                      u (range (count trees))
                      :when (square2? m (trees t) (trees u))]
                  [(trees t) (trees u)])]
    (->> squares
         (count))))