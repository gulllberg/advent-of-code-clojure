(ns advent-of-code.year-2026.day-03
  (:require [ysera.test :refer [is= is is-not]]
            [advent-of-code.grid :refer [parse-grid]]))

(def input (slurp "src/advent_of_code/year_2026/inputs/day03.txt"))
(def test-input "#.###\n.##.#\n##.##\n.#.#.\n.##.#")
(def test-input-2 "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#")
(def test-input-3 "#.#.#\n.....\n#.#.#\n.....\n#.#.#")
(def test-input-4 "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..")

(defn parse-input
  [input]
  (->> (parse-grid input identity #{\#})
       (keys)))

(defn grid-points->row-first-lookup
  [grid]
  (reduce (fn [a [row col]]
            (assoc-in a [row col] true))
          {}
          grid))

(defn get-distances-to-points-to-right
  [grid-points point]
  (let [[row col] point]
    (->> grid-points
         (keep (fn [[r c]]
                 (when (and (= r row)
                            (< col c))
                   (- c col)))))))

(defn count-squares
  [grid-points]
  (let [row-first-lookup (grid-points->row-first-lookup grid-points)]
    (loop [remaining grid-points
           number-of-squares 0]
      (if (empty? remaining)
        number-of-squares
        (let [[p & remaining] remaining
              [row col] p
              distances-to-points-to-right (get-distances-to-points-to-right grid-points p)]
          (recur remaining (reduce (fn [number-of-squares d]
                                     (if (and (get-in row-first-lookup [(+ row d) col])
                                              (get-in row-first-lookup [(+ row d) (+ col d)]))
                                       (inc number-of-squares)
                                       number-of-squares))
                                   number-of-squares
                                   distances-to-points-to-right)))))))

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) 1)
           (is= (part-1 test-input-2) 2)
           (is= (part-1 test-input-3) 5))}
  [input]
  (-> (parse-input input)
      (count-squares)))

(defn get-distances-to-points-to-right-and-not-up
  [grid-points point]
  (let [[row col] point]
    (->> grid-points
         (keep (fn [[r c]]
                 (when (and (<= row r)
                            (< col c))
                   [(- r row) (- c col)]))))))

(defn count-squares-2
  [grid-points]
  (let [row-first-lookup (grid-points->row-first-lookup grid-points)]
    (loop [remaining grid-points
           number-of-squares 0]
      (if (empty? remaining)
        number-of-squares
        (let [[p & remaining] remaining
              distances-to-points-to-right-and-not-up (get-distances-to-points-to-right-and-not-up grid-points p)]
          (recur remaining (reduce (fn [number-of-squares [delta-row delta-col]]
                                     (let [second-corner (mapv + p [delta-row delta-col])
                                           third-corner (mapv + second-corner [delta-col (- delta-row)])
                                           fourth-corner (mapv + third-corner [(- delta-row) (- delta-col)])]
                                       (if (and (get-in row-first-lookup third-corner)
                                                (get-in row-first-lookup fourth-corner))
                                         (inc number-of-squares)
                                         number-of-squares)))
                                   number-of-squares
                                   distances-to-points-to-right-and-not-up)))))))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input-4) 6))}
  [input]
  (-> (parse-input input)
      (count-squares-2)))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 169.882792 msecs"
  ;=> 290

  (time (part-2 input))
  ;; "Elapsed time: 581.789542 msecs"
  ;=> 1115
  )
