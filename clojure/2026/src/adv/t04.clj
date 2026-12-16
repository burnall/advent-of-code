(ns adv.t04
  (:require [adv.util :refer [split-lines]]))

(def input
  (->> "resources/t04.txt"
       (slurp)
       (split-lines)))

(defn iter [[ch & rst] [curr-p & rst-p] pattern]
  (if (or (= curr-p \?) (= ch \?) (= curr-p ch))
    (if (seq? rst)
      (let [pat (conj pattern (if (= \? ch) curr-p ch))
            p' (or rst-p (seq pat))
            pattern' (if (seq? rst-p) pat [])]
          (recur rst p' pattern'))
      true)
    false))

(defn instr? [xs n]
  (iter xs (repeat n \?) []))

(defn instr-len [xs]
  (->> (range 1 100000)
       (filter (partial instr? xs))
       (first)))

(defn solve [lines]
  (->> lines
       (map instr-len)
       (apply +)))

(defn solve2 [lines]
  (->> lines
       (apply str)
       (instr-len)))
