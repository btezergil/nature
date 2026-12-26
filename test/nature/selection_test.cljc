(ns nature.selection-test
  (:require [nature.core :as nature]
            [nature.selection :as selection]
            #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [cljs.test :refer-macros [deftest is testing]])))

(defn- population [scores]
  (mapv (fn [id score] {:guid id :fitness-score score}) (range) scores))

(deftest deterministic-rank-probabilities
  (let [members (population [1000 -5 0])]
    (doseq [[scheme weights] [[:ranked [1 2 3]] [:ranked-tournament [1 2 4]]]]
      (let [draw (selection/parent-draw members {:selection-scheme scheme})
            total (reduce + weights)]
        (with-redefs [rand-int (constantly 0)]
          (doseq [[i expected] (map-indexed vector (mapcat #(repeat %1 %2) weights [1 2 0]))]
            (with-redefs [rand (constantly (/ (+ i 0.5) total))]
              (is (= (nth members expected) (draw))))))))))

(deftest ties-share-position-weights
  (doseq [scores [[0 0] [0 0.0] [0.0 0]]
          scheme [:ranked :ranked-tournament]
          best-score [nil 1]]
    (let [members (population (cond-> scores best-score (conj best-score)))
          options (cond-> {:selection-scheme scheme}
                    (= scheme :ranked-tournament) (assoc :tournament-size (count members)))
          draw (selection/parent-draw members options)
          total (cond (nil? best-score) 3
                      (= scheme :ranked) 6
                      :else 7)]
      (with-redefs [rand-int (constantly 0)]
        (doseq [[index boundary] (map-indexed vector (if best-score [1.5 3] [1.5]))]
          (with-redefs [rand (constantly (- (/ boundary total) 0.001))]
            (is (= (nth members index) (draw))))
          (with-redefs [rand (constantly (+ (/ boundary total) 0.001))]
            (is (= (nth members (inc index)) (draw)))))))))

(deftest evolve-defaults-with-partial-selection-options
  (doseq [scheme [:ranked :ranked-tournament]
          extra [{} {:solutions 2} {:carry-over 2}]]
    (let [final-population (atom nil)
          options (merge {:selection-scheme scheme
                          :monitors [(fn [members _] (reset! final-population members))]}
                         extra)
          solutions (nature/evolve [0] 1 3 1 (constantly 0) [first] [identity] options)]
      (is (= (get extra :solutions 1) (count solutions)))
      (is (= (get extra :carry-over 1) (count (filter #(pos? (:age %)) @final-population)))))))

(deftest fresh-distinct-contestants-per-draw
  (let [members (population [1 2 3 4])
        draw (selection/parent-draw members {:selection-scheme :ranked-tournament :tournament-size 2})
        positions (atom [0 0 1 0])]
    (with-redefs [rand-int (fn [_] (let [i (first @positions)] (swap! positions rest) i))
                  rand (constantly 0.9)]
      (is (= (nth members 3) (draw)))
      (is (= (nth members 1) (draw)))
      (is (empty? @positions)))))

(deftest invalid-options
  (doseq [options [{:selection-scheme :unknown}
                   {:selection-scheme :ranked :tournament-size 3}
                   {:selection-scheme :ranked-tournament :tournament-size 1}
                   {:selection-scheme :ranked-tournament :tournament-size 4}
                   {:selection-scheme :ranked-tournament :tournament-size 2.5}]]
    (is (thrown? #?(:clj Exception :cljs js/Error) (selection/validate-options 3 options)))))

(deftest rank-selection-reaches-all-evolution-entrypoints
  (doseq [scheme [:ranked :ranked-tournament]]
    (let [options {:selection-scheme scheme :initial-population-retries 1 :carry-over 1 :solutions 3}
          binary (fn [parents] (first parents))
          species (fn [id] {:species-id id :population-size 3 :genome-generator (constantly [id])
                            :binary-operators [(fn [a _] [a])]})
          calls (atom [])
          original selection/parent-draw]
      (with-redefs [selection/parent-draw (fn [members opts]
                                            (swap! calls conj (:selection-scheme opts))
                                            (original members opts))]
        (is (= [0 0 0] (mapv :fitness-score (nature/evolve [0] 1 3 1 (constantly 0)
                                                          [binary] [identity] options))))
        (is (= [0 0 0] (mapv :fitness-score (nature/evolve-with-sequence-generator
                                             (constantly [0]) 3 1 (constantly 0)
                                             [binary] [identity] options))))
        (let [result (nature/evolve-cooperatively (species :a) (species :b) 1 (constantly -5) options)]
          (doseq [id [:a :b]]
            (is (= [-5 -5 -5] (mapv :fitness-score (get-in result [:populations id]))))))
        (is (= (repeat 4 scheme) @calls))))))
