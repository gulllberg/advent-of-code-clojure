(ns advent-of-code.year-2026.day-04
  (:require [ysera.test :refer [is= is is-not]]))

(def input (slurp "src/advent_of_code/year_2026/inputs/day04.txt"))
(def test-input "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???")
(def test-input-2 "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r")

(defn reconcile-substring
  [s1 s2]
  (map (fn [c1 c2]
         (if (= c1 \?)
           c2
           c1))
       s1 s2))

(defn compare-substrings
  [s1 s2]
  (let [s1 (reconcile-substring s1 s2)]
    (when (every? true? (map (fn [c1 c2]
                            (or (= c2 \?) (= c1 c2)))
                          s1 s2))
      s1)))

(defn solve-barcode
  {:test (fn []
           (is= (solve-barcode "rgbrgbrgbr") 3)
           (is= (solve-barcode "o??v???y") 5)
           (is= (solve-barcode "??bg?v??") 4))}
  [barcode]
  (loop [len 1]
    (let [[s1 & substrings] (partition len len [] barcode)]
      (if (reduce (fn [s1 s2]
                  (if-let [s1 (compare-substrings s1 s2)]
                    s1
                    (reduced false)))
                s1
                substrings)
        len
        (recur (inc len))))))

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) 16))}
  [input]
  (reduce (fn [a barcode]
            (+ a (solve-barcode barcode)))
          0
          (clojure.string/split-lines input)))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input-2) 16))}
  [input]
  (-> (clojure.string/replace input "\n" "")
      (solve-barcode)))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 17.808709 msecs"
  ;=> 7931

  (time (part-2 input))
  ;; "Elapsed time: 118.601667 msecs"
  ;=> 1591
  )
