(ns advent-of-code.year-2026.day-07-tomas
  (:require [ysera.test :refer [is= is is-not]]))

(def input (->> (slurp "src/advent_of_code/year_2026/inputs/day07.txt")
                (clojure.string/split-lines)))
(def test-input ["A is at 10606,13707"
                 "B is +17,-161 from A"
                 "C is -91,+60 from D"
                 "E is at 10379,13888"
                 "G is +0,-0 from H"
                 "SHOVEL is between F and C"
                 "F is at 9960,13817"
                 "D is between E and B"])

(def is-at #"(\w+) is at (-?\d+),(-?\d+)")
(def is-from #"(\w+) is ([-+]\d+),([-+]\d+) from (\w+)")
(def between #"(\w+) is between (\w+) and (\w+)")

(defn parse-instruction
  [instruction]
  (cond (re-find is-at instruction)
        (let [[_ location x-string y-string] (re-find is-at instruction)]
          {:type        :at
           :location    location
           :coordinates [(read-string x-string) (read-string y-string)]})

        (re-find is-from instruction)
        (let [[_ location x-string y-string from-location] (re-find is-from instruction)]
          {:type                :translation
           :translated-location location
           :from-location       from-location
           :translation         [(read-string x-string) (read-string y-string)]})

        (re-find between instruction)
        (let [[_ between-location location1 location2] (re-find between instruction)]
          {:type             :between
           :between-location between-location
           :location1        location1
           :location2        location2})))

(def parsed-instructions (->> input
                              (map parse-instruction)))

(defn manageable?
  [atlas instruction]
  (case (:type instruction)
    :at true

    :translation
    (or (get atlas (:translated-location instruction))
        (get atlas (:from-location instruction)))

    :between
    (->> [(get atlas (:between-location instruction))
          (get atlas (:location1 instruction))
          (get atlas (:location2 instruction))]
         (remove nil?)
         (count)
         (< 1))))

(defn add-to-atlas
  [atlas instruction]
  (cond (= (:type instruction) :at)
        (assoc atlas (:location instruction) (:coordinates instruction))

        (= (:type instruction) :translation)
        (if (get atlas (:from-location instruction))
          (assoc atlas (:translated-location instruction)
                       (mapv + (:translation instruction) (get atlas (:from-location instruction))))
          (assoc atlas (:from-location instruction)
                       (mapv - (get atlas (:translated-location instruction))
                             (:translation instruction))))

        (= (:type instruction) :between)
        (let [{location1 :location1 location2 :location2 location :between-location} instruction]
          (cond (and (get atlas location1) (get atlas location2))
                (assoc atlas location (->> (mapv + (get atlas location1) (get atlas location2))
                                           (mapv (fn [x] (quot x 2)))))

                (and (get atlas location) (get atlas location2))
                (assoc atlas location1 (mapv - (mapv (fn [x] (* 2 x)) (get atlas location))
                                             (get atlas location2)))

                (and (get atlas location) (get atlas location1))
                (assoc atlas location2 (mapv - (mapv (fn [x] (* 2 x)) (get atlas location))
                                             (get atlas location1)))))))

; A --- C --- B     A = C + (C - B) = 2 C - B

(defn create-map
  [instructions]
  (loop [instructions instructions
         atlas {}]
    (let [{atlas                  :atlas
           unhandled-instructions :unhandled-instructions}
          (->> instructions
               (reduce (fn [a instruction]
                         (if (manageable? (:atlas a) instruction)
                           (update a :atlas add-to-atlas instruction)
                           (update a :unhandled-instructions conj instruction)))
                       {:atlas                  atlas
                        :unhandled-instructions []}))]
      (cond (empty? instructions)
            {:atlas atlas :instructions []}

            (= unhandled-instructions instructions)
            {:atlas atlas :instructions unhandled-instructions}

            :else
            (recur unhandled-instructions atlas)))))

(defn find-x-variables
  [instructions]
  (loop [instructions instructions
         x-instructions []
         variables #{"X"}]
    (let [a (->> instructions
                 (reduce (fn [a instruction]
                           (case (:type instruction)
                             :at
                             (if (contains? variables (:location instruction))
                               (update a :x-instructions conj instruction)
                               (update a :unhandled-instructions conj instruction))
                             :translation
                             (if (empty? (clojure.set/intersection #{(:from-location instruction)
                                                                     (:translated-location instruction)}
                                                                   variables))
                               (update a :unhandled-instructions conj instruction)
                               (-> a
                                   (update :x-instructions conj instruction)
                                   (update :variables conj (:from-location instruction) (:translated-location instruction))))
                             :between
                             (if (empty? (clojure.set/intersection #{(:between-location instruction)
                                                                     (:location1 instruction)
                                                                     (:location2 instruction)}
                                                                   variables))
                               (update a :unhandled-instructions conj instruction)
                               (-> a
                                   (update :x-instructions conj instruction)
                                   (update :variables conj (:between-location instruction) (:location1 instruction) (:location2 instruction))))))
                         {:x-instructions         x-instructions
                          :variables              variables
                          :unhandled-instructions []}))]
      (if (= x-instructions (:x-instructions a))
        a
        (recur (:unhandled-instructions a)
               (:x-instructions a)
               (:variables a))))))

(defn replace-location
  {:test (fn []
           (is= (replace-location "TKQPJF" "TKQPJF" "(map + [1 1] GNS)")
                "(map + [1 1] GNS)")
           (is= (replace-location "(map + [1 1] GNS)" "GNS" "(map + [1 1] DFTT)")
                "(map + [1 1] (map + [1 1] DFTT))")
           (is= (replace-location "(map + [1 1] GNSD)" "GNS" "(map + [1 1] DFTT)")
                "(map + [1 1] GNSD)"))}
  [location from-variable expression]
  (if (clojure.string/includes? location from-variable)
    (clojure.string/replace location (re-pattern (str "\\b" from-variable "\\b")) expression)
    location))

(defn replace-translation-variable
  [instruction from-variable to-expression]
  (case (:type instruction)
    :between
    (-> instruction
      (update :between-location replace-location from-variable to-expression)
      (update :location1 replace-location from-variable to-expression)
      (update :location2 replace-location from-variable to-expression))
    :translation
    (-> instruction
      (update :from-location replace-location from-variable to-expression)
        (update :translated-location replace-location from-variable to-expression))))

(defn replace-one-translate-instruction
  [instructions]
  (let [instruction (some (fn [instruction]
                            (when (= :translation (:type instruction))
                              instruction))
                          instructions)
        from-variable (:translated-location instruction)
        to-expression (str "(mapv + " (:translation instruction) " " (:from-location instruction) ")")]
    (if-not instruction
      instructions
      (reduce (fn [a i]
                (if (= i instruction)
                  a
                  (conj a (replace-translation-variable i from-variable to-expression))))
              []
              instructions))))

(defn replace-all-translate-instructions
  [instructions]
  (loop [instructions instructions]
    (println (count instructions))
    (let [new-instructions (replace-one-translate-instruction instructions)]
      (if (= instructions new-instructions)
        instructions
        (recur new-instructions)))))

(defn add-initial-values
  [atlas instructions]
  (map (fn [instruction]
         (if (= (:type instruction) :between)
           (let [{between-location :between-location location1 :location1 location2 :location2} instruction]
             (cond-> instruction
                     (get atlas between-location) (assoc :between-location (str (get atlas between-location)))
                     (get atlas location1) (assoc :location1 (str (get atlas location1)))
                     (get atlas location2) (assoc :location2 (str (get atlas location2)))))
           instruction))
       instructions))

;; location1 between-location location2
;; location1+location2 = 2*between-location

(defn expression-number?
  [location]
  (not (re-find #"[A-Z]" location)))

(defn variable?
  [location]
  (re-find #"^[A-Z]+$" location))

(defn replace-one-between-instruction-1
  [instructions]
  (let [instruction (some (fn [instruction]
                            (when (and (not= (:between-location instruction) "X")
                                       (variable? (:location1 instruction)))
                              instruction))
                          instructions)
        from-variable (:location1 instruction)
        to-expression (str "(mapv - (mapv * [2 2] " (:between-location instruction) ") " (:location2 instruction) ")")]
    (if-not instruction
      instructions
      (reduce (fn [a i]
                (if (= i instruction)
                  a
                  (conj a (replace-translation-variable i from-variable to-expression))))
              []
              instructions))))

(defn replace-all-between-instructions-1
  [instructions]
  (loop [instructions instructions]
    (println (count instructions))
    (let [new-instructions (replace-one-between-instruction-1 instructions)]
      (if (= instructions new-instructions)
        instructions
        (recur new-instructions)))))

(defn replace-one-between-instruction-2
  [instructions]
  (let [instruction (some (fn [instruction]
                            (when (and (not= (:between-location instruction) "X")
                                       (variable? (:location2 instruction)))
                              instruction))
                          instructions)
        from-variable (:location2 instruction)
        to-expression (str "(mapv - (mapv * [2 2] " (:between-location instruction) ") " (:location1 instruction) ")")]
    (if-not instruction
      instructions
      (reduce (fn [a i]
                (if (= i instruction)
                  a
                  (conj a (replace-translation-variable i from-variable to-expression))))
              []
              instructions))))

(defn replace-all-between-instructions-2
  [instructions]
  (loop [instructions instructions]
    (println (count instructions))
    (let [new-instructions (replace-one-between-instruction-2 instructions)]
      (if (= instructions new-instructions)
        instructions
        (recur new-instructions)))))

(defn replace-one-between-instruction-between
  [instructions]
  (let [instruction (some (fn [instruction]
                            (when (and (not= (:between-location instruction) "X")
                                       (variable? (:between-location instruction)))
                              instruction))
                          instructions)
        from-variable (:between-location instruction)
        to-expression (str "(mapv quot [2 2] (mapv + " (:location1 instruction) " " (:location2 instruction) "))")]
    (if-not instruction
      instructions
      (reduce (fn [a i]
                (if (= i instruction)
                  a
                  (conj a (replace-translation-variable i from-variable to-expression))))
              []
              instructions))))

(defn replace-all-between-instructions-between
  [instructions]
  (loop [instructions instructions]
    (println (count instructions))
    (let [new-instructions (replace-one-between-instruction-between instructions)]
      (if (= instructions new-instructions)
        instructions
        (recur new-instructions)))))

(comment
  (create-map (map parse-instruction test-input))
  (def m (create-map parsed-instructions))
  (def atlas (:atlas m))
  (def instructions (:instructions m))

  (count instructions)

  (def findings (find-x-variables parsed-instructions))
  (count (:unhandled-instructions findings))
  (count (:x-instructions findings))
  (count (:variables findings))

  (def real-problem-instructions (:x-instructions (find-x-variables parsed-instructions)))
  (def real-m (create-map real-problem-instructions))
  (count (:instructions real-m))


  (eval (read-string "(map + [1 1] [2 3])"))
  (eval '(map + [1 1] [2 3]))



  (def real-real-instructions (replace-all-translate-instructions (add-initial-values (:atlas real-m) (:instructions real-m))))

  (def real-3-instructions (replace-all-between-instructions-1 real-real-instructions))
  (def real-4-instructions (replace-all-between-instructions-2 real-3-instructions))
  (def real-5-instructions (replace-all-between-instructions-between real-4-instructions))

  )