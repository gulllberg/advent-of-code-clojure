(ns advent-of-code.year-2026.day-08
  (:require [ysera.test :refer [is= is is-not]]
            [clojure.math]))

(def input (slurp "src/advent_of_code/year_2026/inputs/day08.txt"))
(def test-input "Seed: abcde\nPassword start: 60\nPassword length: 8")

(defn parse-input
  [input]
  (let [[_ seed] (re-find #"Seed: (\w+)" input)
        [_ start-string] (re-find #"Password start: (\d+)" input)
        [_ length-string] (re-find #"Password length: (\d+)" input)]
    [seed (read-string start-string) (read-string length-string)]))

(defn iteration-n
  [password n]
  (let [start (dec n)]
    (str password (clojure.string/reverse (subs password start (+ start n))))))

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) "dceacbed"))}
  [input]
  (let [[seed start length] (parse-input input)
        password-length-needed (dec (+ start length))]
    (loop [password seed
           n 1]
      (if (> (count password) password-length-needed)
        (subs password (dec start) (+ (dec start) length))
        (recur (iteration-n password n) (inc n))))))

;; After the seed, characters are added 1,2,3,...,N characters at a time (per iteration).
;; Meaning you can calculate for a given position which iteration it belongs to
;; and also which index it had in that block of characters.
;; You can then recur with the position it came from until you reach the seed.
(defn get-character-at-position
  [seed position]
  (if (<= position (count seed))
    (subs seed (dec position) position)
    (let [position-ignoring-seed (- position (count seed))
          N (clojure.math/ceil (+ -0.5 (clojure.math/sqrt (+ 0.25 (* 2 position-ignoring-seed)))))
          ;; 0 indexed
          index-in-block (- position-ignoring-seed (/ (* N (dec N)) 2) 1)
          reversed-index (- N index-in-block 1)
          new-position-to-check (+ N reversed-index)]
      (get-character-at-position seed new-position-to-check))))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input 100000000000000) "edebcaac")
           (is= (part-2 test-input 0) "dceacbed"))}
  [input number-to-add]
  (let [[seed start length] (parse-input input)]
    (reduce (fn [password index]
              (str password (get-character-at-position seed (+ number-to-add start index))))
            ""
            (range length))))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 0.393584 msecs"
  ;=> "krbknbpwkngqpwkr"

  (time (part-2 input 100000000000000))
  ;; "Elapsed time: 0.292584 msecs"
  ;=> "bgqkwkrbgqpwnkrb"
  )
