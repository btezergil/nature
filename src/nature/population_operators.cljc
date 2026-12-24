(ns nature.population-operators
  "Functions that span or operate against entire populations"
  (:require [cljx-sampling.core :as rnd]
            [nature.initialization-operators :as io]
            [nature.selection :as selection]))

(defn keep-elite
  "Find the top `number-to-keep` individuals in `population`, and increment their ages by 1"
  [population number-to-keep]
  (map #(update % :age inc) (take number-to-keep (sort-by :fitness-score #(> %1 %2) population))))

(defn weighted-selection-of-population
  "Pick `total-retreived` individuals from `population` with a relative probability of
  the individual's fitness score divided by the population's aggregate fitness score"
  ([population total-retrieved]
   (take total-retrieved (rnd/sample population :weigh :fitness-score :replace true)))
  ([population total-retrieved replace?]
   (take total-retrieved (rnd/sample population :weigh :fitness-score :replace replace?))))

(defn- offspring
  [population number-needed binary-operator-set unary-operator-set settings]
  (when (pos? number-needed)
    (let [select-pair (if (= :fitness-proportional (get settings :selection-scheme :fitness-proportional))
                        #(weighted-selection-of-population population 2)
                        (let [draw (selection/parent-draw population settings)]
                          #(vector (draw) (draw))))
          binary-pop (repeatedly number-needed #((rand-nth binary-operator-set) (select-pair)))]
      (#?(:clj pmap :cljs map)
       #((rand-nth unary-operator-set) %) binary-pop))))

(defn advance-generation
  "Create offspring, carry over elites and optionally insert new individuals."
  ([population population-size binary-operator-set unary-operator-set]
   (advance-generation population population-size binary-operator-set unary-operator-set {}))
  ([population population-size binary-operator-set unary-operator-set settings]
   (selection/validate-options (count population) settings)
   (let [carry-over (get settings :carry-over 0)]
     (concat (offspring population (- population-size carry-over) binary-operator-set unary-operator-set settings)
             (keep-elite population carry-over))))
  ([population population-size generator-fn fitness-fn binary-operator-set unary-operator-set settings]
   (let [insert-new (get settings :insert-new 0)
         next-gen (advance-generation population (- population-size insert-new)
                                      binary-operator-set unary-operator-set settings)]
     (concat next-gen (io/build-population insert-new generator-fn fitness-fn)))))
