(ns advent-of-code.year-2026.day-01
  (:require [ysera.test :refer [is= is is-not]]))

(def input (slurp "src/advent_of_code/year_2026/inputs/day01.txt"))
(def test-input "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76")

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) 186276))}
  [input]
  (->> (re-seq #"\d+" input)
       (map read-string)
       (frequencies)
       (sort-by second)
       (take-last 3)
       (map first)
       (apply *)))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input) 193050))}
  [input]
  (->> (re-seq #"\d+" input)
       (map read-string)
       (frequencies)
       (sort-by second)
       (take 3)
       (map first)
       (apply *)))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 9.196833 msecs"
  ;=> 239018234

  (time (part-2 input))
  ;; "Elapsed time: 4.175917 msecs"
  ;=> 136246968
  )
