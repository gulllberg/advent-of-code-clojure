(ns advent-of-code.year-2026.day-02
  (:require [ysera.test :refer [is= is is-not]]
            [ysera.collections :refer [index-of]]))

(def input (slurp "src/advent_of_code/year_2026/inputs/day02.txt"))
(def test-input "obbvb")
(def test-input-2 "rybryb")

(def order ["r" "o" "y" "g" "b" "v"])

(defn calculate-distances
  []
  (reduce (fn [a start]
            (let [start-pos (index-of order start)]
              (reduce (fn [a end]
                        (let [end-pos (index-of order end)]
                          (if (> end-pos start-pos)
                            (assoc-in a [start end] (- end-pos start-pos))
                            (assoc-in a [start end] (+ 6 (- end-pos start-pos))))))
                      (assoc a start {})
                      order)))
          {}
          order))

(def distances (calculate-distances))

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) 16))}
  [input]
  (->> (partition 2 1 (clojure.string/split (str "r" input) #""))
       (reduce (fn [a [start end]]
                 (+ a (get-in distances [start end])))
               0)))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input-2) 32))}
  [input]
  (let [counts (-> (clojure.string/split input #"")
                   (frequencies))]
    (->> (conj order "r")
         (rest)
         (reverse)
         (reduce (fn [[steps prev] curr]
                   (let [curr-count (get counts curr 0)]
                     (if (zero? curr-count)
                       [steps prev]
                       ;; Contributions from
                       ;; - Getting to current (consumes one)
                       ;; - All remaining times we can loop the same waypoint colour
                       (let [from-curr (* (dec curr-count) 6)
                             from-prev (get-in distances [prev curr])]
                         [(+ steps from-curr from-prev) curr])))
                   )
                 [0 "r"])
         (first))))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 1.279292 msecs"
  ;=> 3937

  (time (part-2 input))
  ;; "Elapsed time: 1.413541 msecs"
  ;=> 6397
  )
