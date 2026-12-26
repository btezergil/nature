(ns nature.selection
  "Parent selection from scored populations."
  (:require [nature.panel-selectors :as selectors]))

(defn validate-options
  [population-size {:keys [selection-scheme tournament-size]
                    :or {selection-scheme :fitness-proportional tournament-size 3}
                    :as options}]
  (when-not (#{:fitness-proportional :ranked :ranked-tournament} selection-scheme)
    (throw (ex-info "Unknown :selection-scheme." {:selection-scheme selection-scheme})))
  (when (and (contains? options :tournament-size) (not= selection-scheme :ranked-tournament))
    (throw (ex-info ":tournament-size requires :ranked-tournament." {})))
  (when (and (= selection-scheme :ranked-tournament)
             (not (and (integer? tournament-size) (<= 2 tournament-size population-size))))
    (throw (ex-info ":tournament-size must be an integer from 2 through population size."
                    {:tournament-size tournament-size :population-size population-size})))
  options)

(defn- ranked-weights
  "Average the weights of tied positions so that ties share their total probability."
  [population tournament?]
  (let [n (count population)
        ordered (sort-by :fitness-score population)]
    (loop [remaining (seq ordered)
           start 0
           entries []]
      (if-let [candidate (first remaining)]
        ;; Use the sort's numeric equality, including ties such as 0 and 0.0.
        (let [score (:fitness-score candidate)
              [group remaining] (split-with #(zero? (compare score (:fitness-score %))) remaining)
              end (+ start (count group))
              weights (map (fn [i]
                             (if tournament?
                               ;; Scale by the highest power to avoid overflow.
                               (Math/pow 2.0 (- i (dec n)))
                               (inc i)))
                           (range start end))
              weight (/ (reduce + weights) (count group))]
          (recur remaining end (into entries (map #(vector % weight) group))))
        entries))))

(defn- weighted-draw [entries]
  (let [cumulative (vec (reductions + (map second entries)))
        total (peek cumulative)]
    (fn []
      (let [target (* (rand) total)]
        (loop [lo 0 hi (dec (count entries))]
          (if (= lo hi)
            (first (nth entries lo))
            (let [mid (quot (+ lo hi) 2)]
              (if (< target (nth cumulative mid))
                (recur lo mid)
                (recur (inc mid) hi)))))))))

(defn- contestants
  "Partial Fisher-Yates shuffle, sampling distinct population positions."
  [population k]
  (loop [pool population remaining (count population) sample []]
    (if (= k (count sample))
      sample
      (let [i (rand-int remaining)
            last-index (dec remaining)]
        (recur (assoc pool i (nth pool last-index))
               last-index
               (conj sample (nth pool i)))))))

(defn parent-draw
  "Return a zero-argument parent sampler for a rank-based scheme."
  [population {:keys [selection-scheme tournament-size] :or {tournament-size 3} :as options}]
  (let [population (vec population)]
    (validate-options (count population) options)
    (when-not (and (seq population) (every? #(selectors/finite-number? (:fitness-score %)) population))
      (throw (ex-info "Rank selection requires a non-empty population with finite scores." {})))
    (case selection-scheme
      :ranked (weighted-draw (ranked-weights population false))
      :ranked-tournament (fn []
                           (let [sample (contestants population tournament-size)]
                             ((weighted-draw (ranked-weights sample true))))))))
