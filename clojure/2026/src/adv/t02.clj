(ns adv.t02)

(def indexes {\r 0, \o 1, \y 2, \g 3, \b 4, \v 5})

(defn dist [a b] 
  (let [d (- (indexes b) (indexes a))] 
    (if (> d 0)
      d
      (+ 6 d))))

(def input
  (->> "resources/t02.txt"
       (slurp)))

(defn solve [xs] 
  (->> xs
       (cons \r)     
       (partition 2 1)
       (map (partial apply dist))
       (apply +)))

(def all-by-dist
  (->> (for [k (keys indexes)]
         [k (sort-by #(dist k %) > (keys indexes))])
       (into {})))

(defn step [freq key]
  (if-let [nkey (->> key
                     (all-by-dist)
                     (filter #(pos? (get freq % 0)))
                     (first))]
    (+ (if (= key nkey) 
           (* (freq key) 6)
           (dist key nkey)) 
       (step (update freq nkey #(if (= key nkey) 0 (dec %))) nkey))
    0))

(defn solve2 [xs key]
  (let [fr (frequencies xs)]
    (step fr key)))
