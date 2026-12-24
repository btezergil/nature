(ns nature.coevolution
  "Implementation helpers for two-species cooperative coevolution."
  (:require [nature.initialization-operators :as io]
            [nature.population-presets :as pp]
            [nature.panel :as panel]
            [nature.oracle :as oracle]
            [nature.credit :as credit]
            [nature.panel-selectors :as panel-selectors]
            [nature.selection :as selection]))

(defn- fail
  [message data]
  (throw (ex-info message data)))

(defn- require-condition
  [condition message data]
  (when-not condition
    (fail message data)))

(defn- validate-species
  [species]
  (let [{:keys [species-id population-size genome-generator binary-operators
                unary-operators carry-over insert-new]} species]
    (require-condition (keyword? species-id)
                       "A species configuration requires a keyword :species-id."
                       {:species species})
    (require-condition (and (int? population-size) (pos? population-size))
                       "A species :population-size must be a positive integer."
                       {:species-id species-id :population-size population-size})
    (require-condition (fn? genome-generator)
                       "A species :genome-generator must be a function."
                       {:species-id species-id})
    (require-condition (and (coll? binary-operators) (every? fn? binary-operators))
                       "A species :binary-operators must be a collection of functions."
                       {:species-id species-id})
    (require-condition (and (coll? unary-operators) (every? fn? unary-operators))
                       "A species :unary-operators must be a collection of functions."
                       {:species-id species-id})
    (require-condition (and (int? carry-over) (not (neg? carry-over)))
                       "A species :carry-over must be a non-negative integer."
                       {:species-id species-id :carry-over carry-over})
    (require-condition (and (int? insert-new) (not (neg? insert-new)))
                       "A species :insert-new must be a non-negative integer."
                       {:species-id species-id :insert-new insert-new})
    (require-condition (<= (+ carry-over insert-new) population-size)
                       "The sum of :carry-over and :insert-new cannot exceed :population-size."
                       {:species-id species-id
                        :population-size population-size
                        :carry-over carry-over
                        :insert-new insert-new})
    species))

(defn- normalize-species
  [species]
  (validate-species
   (merge {:binary-operators []
           :unary-operators []
           :carry-over 1
           :insert-new 0}
          species)))

(defn- unscored-individual
  [genome parents age]
  {:genetic-sequence genome
   :guid (io/uuid)
   :parents parents
   :age age
   :fitness-score nil})

(defn- initialize-population
  [{:keys [population-size genome-generator]}]
  (vec (repeatedly population-size
                   #(unscored-individual (genome-generator)
                                         pp/initializer-name
                                         pp/default-age))))

(defn- validate-supplied-populations
  [species populations scored?]
  (require-condition (and (map? populations)
                          (= (set (map :species-id species)) (set (keys populations))))
                     "Supplied populations must contain exactly the configured species."
                     {:species-ids (mapv :species-id species)})
  (doseq [{:keys [species-id population-size]} species
          :let [population (get populations species-id)]]
    (require-condition (and (sequential? population) (= population-size (count population)))
                       "Supplied population size must match its species configuration."
                       {:species-id species-id :population-size population-size})
    (doseq [individual population]
      (require-condition (and (panel/valid-reference? individual)
                              (seq (:guid individual))
                              (int? (:age individual)) (not (neg? (:age individual)))
                              (coll? (:parents individual)) (seq (:parents individual)))
                         "Supplied individuals require a non-empty genome and GUID, non-negative integer age, and parents."
                         {:species-id species-id :individual individual})
      (when scored?
        (require-condition (panel-selectors/finite-number? (:fitness-score individual))
                           "Population refresh requires finite evaluated fitness for every individual."
                           {:species-id species-id :guid (:guid individual)}))))
  (panel/validate-populations populations)
  populations)

(defn- clear-population-fitness
  [populations]
  (into {} (map (fn [[id population]]
                 [id (mapv #(assoc % :fitness-score nil) population)]) populations)))

(defn- starting-populations
  [species-a species-b options]
  (if (contains? options :initial-populations)
    (clear-population-fitness
     (validate-supplied-populations [species-a species-b] (:initial-populations options) false))
    {(:species-id species-a) (initialize-population species-a)
     (:species-id species-b) (initialize-population species-b)}))

(defn refresh-populations
  "Retain the highest-scored members and replace explicit counts per species.
  Inputs must be evaluated in the intended context. Ties retain source order.
  All returned fitness is nil; evaluate the refreshed populations before use."
  [species-a species-b populations replacement-counts]
  (let [species [(normalize-species species-a) (normalize-species species-b)]
        ids (set (map :species-id species))]
    (require-condition (= 2 (count ids)) "Cooperating species must have distinct :species-id values." {})
    (validate-supplied-populations species populations true)
    (require-condition (and (map? replacement-counts) (= ids (set (keys replacement-counts))))
                       "Replacement counts must contain exactly the configured species." {})
    ;; Validate the entire request before invoking either generator.
    (doseq [{:keys [species-id population-size]} species
            :let [n (get replacement-counts species-id)]]
      (require-condition (and (int? n) (<= 0 n population-size))
                         "Replacement count must be an integer between zero and population size."
                         {:species-id species-id :replacement-count n :population-size population-size}))
    (let [refreshed
          (into {}
                (for [{:keys [species-id population-size genome-generator]} species
                      :let [population (get populations species-id)
                            n (get replacement-counts species-id)
                            retained (if (zero? n) population
                                         (take (- population-size n) (sort-by :fitness-score > population)))
                            newcomers (vec (repeatedly n #(unscored-individual
                                                           (genome-generator) pp/initializer-name pp/default-age)))
                            old-guids (set (map :guid population))]]
                  (do
                    (require-condition (not-any? #(contains? old-guids (:guid %)) newcomers)
                                       "New individuals must have fresh GUIDs." {:species-id species-id})
                    [species-id (vec (concat retained newcomers))])))]
      (validate-supplied-populations species refreshed false)
      (clear-population-fitness refreshed))))

(defn- collaboration-pairs
  [population-a population-b mode opponents]
  (case mode
    :cartesian
    (vec (for [a population-a
               b population-b]
           [a b]))

    :balanced
    (let [size-a (count population-a)
          size-b (count population-b)]
      (require-condition (= size-a size-b)
                         "Balanced collaboration requires equally sized populations so every member can have exactly K opponents."
                         {:population-size-a size-a :population-size-b size-b})
      (require-condition (and (int? opponents) (pos? opponents))
                         "Balanced collaboration :opponents must be a positive integer."
                         {:opponents opponents})
      (require-condition (<= opponents size-a)
                         "Balanced collaboration :opponents cannot exceed either population size."
                         {:opponents opponents :population-size size-a})
      (let [shuffled-a (vec (shuffle population-a))
            shuffled-b (vec (shuffle population-b))]
        (vec (for [a-index (range size-a)
                   offset (range opponents)]
               [(nth shuffled-a a-index)
                (nth shuffled-b (mod (+ a-index offset) size-b))]))))

    (fail "Unknown collaboration mode."
          {:collaboration-mode mode :supported-modes #{:balanced :cartesian}})))

(defn- evaluate-populations
  [species-a species-b population-a population-b mode opponents fitness-fn credit-fn generation]
  (let [id-a (:species-id species-a)
        id-b (:species-id species-b)
        pairs (collaboration-pairs population-a population-b mode opponents)
        collaborations
        (into []
              (map (fn [{:keys [score] :as record}]
                     (require-condition (panel-selectors/finite-number? score)
                                        "The collaboration fitness function must return a finite number."
                                        {:species-a id-a :species-b id-b :score score})
                     record))
              (#?(:clj pmap :cljs map)
               (fn [[individual-a individual-b]]
                 (let [score (fitness-fn (:genetic-sequence individual-a)
                                         (:genetic-sequence individual-b))]
                   {:participants {id-a (:guid individual-a)
                                   id-b (:guid individual-b)}
                    :genomes {id-a (:genetic-sequence individual-a)
                              id-b (:genetic-sequence individual-b)}
                    :score score}))
               pairs))
        ;; Each pair contributes once to each participant. Index by species as
        ;; well as GUID so partner identities cannot mix the two directions.
        encounters (reduce
                    (fn [index {:keys [participants] :as record}]
                      (reduce (fn [index [id other-id]]
                                (update index [id (get participants id)] (fnil conj [])
                                        (assoc record
                                               :focal-species-id id
                                               :focal-guid (get participants id)
                                               :collaborator-species-id other-id
                                               :collaborator-guid (get participants other-id))))
                              index [[id-a id-b] [id-b id-a]]))
                    {} collaborations)
        assign-score (fn [id other-id individual]
                       (assoc individual :fitness-score
                              (credit/assign credit-fn
                                {:generation generation :collaboration-mode mode
                                 :species-id id :individual individual
                                 :collaborator-species-id other-id
                                 :encounters (get encounters [id (:guid individual)])})))]
    {:populations {id-a (mapv #(assign-score id-a id-b %) population-a)
                   id-b (mapv #(assign-score id-b id-a %) population-b)}
     :collaborations collaborations}))

(defn- selection-weights
  [population]
  (let [minimum (apply min (map :fitness-score population))
        shift (if (pos? minimum) 0 (- 1 minimum))]
    (mapv #(+ shift (:fitness-score %)) population)))

(defn- weighted-parent
  [population]
  (let [weights (selection-weights population)
        total (reduce + weights)
        target (* (rand) total)]
    (loop [remaining population
           remaining-weights weights
           cumulative 0]
      (let [candidate (first remaining)
            next-cumulative (+ cumulative (first remaining-weights))]
        (if (or (nil? (next remaining)) (>= next-cumulative target))
          candidate
          (recur (next remaining) (next remaining-weights) next-cumulative))))))

(defn- child-genomes
  [binary-operator parent-a parent-b species-id]
  (let [children (binary-operator (:genetic-sequence parent-a)
                                  (:genetic-sequence parent-b))]
    (require-condition (and (coll? children) (seq children) (every? coll? children))
                       "A cooperative binary operator must return one or more child genomes."
                       {:species-id species-id :returned children})
    children))

(defn- mutate-genome
  [genome unary-operators species-id]
  (if (seq unary-operators)
    (let [mutated ((rand-nth (vec unary-operators)) genome)]
      (require-condition (coll? mutated)
                         "A cooperative unary operator must return one genome."
                         {:species-id species-id :returned mutated})
      mutated)
    genome))

(defn- offspring
  [population number-needed {:keys [species-id binary-operators unary-operators] :as species}]
  (require-condition (seq binary-operators)
                     "At least one binary operator is required when offspring must be created."
                     {:species-id species-id :offspring-needed number-needed})
  (let [draw (if (= :fitness-proportional (get species :selection-scheme :fitness-proportional))
               #(weighted-parent population)
               (selection/parent-draw population species))]
    (loop [children []]
      (if (>= (count children) number-needed)
        (subvec (vec children) 0 number-needed)
        (let [parent-a (draw)
              parent-b (draw)
              operator (rand-nth (vec binary-operators))
              genomes (child-genomes operator parent-a parent-b species-id)
              new-children (mapv #(unscored-individual
                                   (mutate-genome % unary-operators species-id)
                                   [(:guid parent-a) (:guid parent-b)]
                                   pp/default-age)
                                 genomes)]
          (recur (into children new-children)))))))

(defn- advance-population
  [population {:keys [population-size genome-generator carry-over insert-new]
               :as species}]
  (let [elite (mapv #(-> % (update :age inc) (assoc :fitness-score nil))
                    (take carry-over (sort-by :fitness-score > population)))
        inserted (vec (repeatedly insert-new
                                  #(unscored-individual (genome-generator)
                                                        pp/initializer-name
                                                        pp/default-age)))
        needed (- population-size carry-over insert-new)]
    (vec (concat elite (when (pos? needed) (offspring population needed species)) inserted))))

(defn- monitor!
  [monitors state]
  (doseq [monitor monitors]
    (monitor state)))

(defn- top-count
  [population-size final-ratio]
  #?(:clj (long (Math/ceil (* population-size final-ratio)))
     :cljs (long (js/Math.ceil (* population-size final-ratio)))))

(defn- final-collaborations
  [species-a species-b populations final-ratio final-evaluation-fn collaboration-fitness-fn final-evaluation?]
  (let [id-a (:species-id species-a)
        id-b (:species-id species-b)
        select (fn [id population-size]
                 (vec (take (top-count population-size final-ratio)
                            (sort-by :fitness-score > (get populations id)))))
        solutions-a (select id-a (:population-size species-a))
        solutions-b (select id-b (:population-size species-b))
        evaluator (or final-evaluation-fn collaboration-fitness-fn)
        results (if final-evaluation?
                  (vec (for [individual-a solutions-a
                             individual-b solutions-b]
                         {:participants {id-a individual-a
                                         id-b individual-b}
                          :result (evaluator (:genetic-sequence individual-a)
                                             (:genetic-sequence individual-b))}))
                  [])]
    (cond-> {:solutions {id-a solutions-a id-b solutions-b}
             :final-collaborations results}
      (not final-evaluation?) (assoc :final-evaluation-status :skipped))))

(defn- evolve-panel
  [species-a species-b generations fitness-fn options {:keys [credit-fn metadata]}]
  (let [selection-fns (panel/validate-selectors
                       (get options :panel-selection-fns [(panel-selectors/random-members 1)]))
        id-a (:species-id species-a)
        id-b (:species-id species-b)
        species {id-a species-a id-b species-b}
        initial (starting-populations species-a species-b options)]
    (loop [generation 0
           populations initial
           panel-state (panel/bootstrap initial)
           history {}]
      (let [terminal? (>= generation generations)
            evaluated (merge {:generation generation :collaboration-mode :panel}
                             panel-state metadata
                             (panel/evaluate id-a id-b populations (:panels panel-state)
                                             fitness-fn credit-fn generation))
            history (panel/update-history history evaluated)
            evaluated (assoc evaluated :panel-history history)
            next-state (when-not terminal? (panel/next-panels selection-fns species evaluated))
            state (assoc evaluated :next-panels (:panels next-state)
                                   :next-panel-provenance (:panel-provenance next-state))]
        (monitor! (:monitors options) state)
        (if terminal?
          (merge state
                 (final-collaborations species-a species-b (:populations state)
                                       (get options :final-ratio 1.0)
                                       (:final-evaluation-fn options) fitness-fn
                                       (get options :final-evaluation? true)))
          (recur (inc generation)
                 {id-a (advance-population (get-in state [:populations id-a]) species-a)
                  id-b (advance-population (get-in state [:populations id-b]) species-b)}
                 next-state history))))))

(defn- evolve-oracle
  [species-a species-b generations options {:keys [credit-fn metadata]}]
  (let [id-a (:species-id species-a)
        id-b (:species-id species-b)
        _ (oracle/validate-options [id-a id-b] options)]
    (loop [generation 0
           populations (starting-populations species-a species-b options)]
      (let [evaluated (oracle/evaluate populations (:oracle-fitness-fns options)
                                       (:oracle-reference-metadata options) credit-fn generation)
            state (merge {:generation generation :collaboration-mode :oracle}
                         metadata evaluated)]
        (monitor! (:monitors options) state)
        (if (>= generation generations)
          (merge state (final-collaborations species-a species-b (:populations state)
                                            (get options :final-ratio 1.0)
                                            (:final-evaluation-fn options) nil
                                            (get options :final-evaluation? true)))
          (recur (inc generation)
                 {id-a (advance-population (get-in state [:populations id-a]) species-a)
                  id-b (advance-population (get-in state [:populations id-b]) species-b)}))))))

(defn evolve
  [species-a species-b generations collaboration-fitness-fn options]
  (require-condition (and (int? generations) (not (neg? generations)))
                     "The generation count must be a non-negative integer."
                     {:generations generations})
  (let [selection-options (select-keys options [:selection-scheme :tournament-size])
        species-a (merge (normalize-species species-a) selection-options)
        species-b (merge (normalize-species species-b) selection-options)
        _ (selection/validate-options (:population-size species-a) species-a)
        _ (selection/validate-options (:population-size species-b) species-b)
        id-a (:species-id species-a)
        id-b (:species-id species-b)
        mode (get options :collaboration-mode :balanced)
        opponents (get options :opponents 1)
        final-ratio (get options :final-ratio 1.0)
        final-evaluation? (get options :final-evaluation? true)
        final-evaluation-fn (:final-evaluation-fn options)
        monitors (or (:monitors options) [])]
    (require-condition (if (= mode :oracle)
                         (or (nil? collaboration-fitness-fn) (fn? collaboration-fitness-fn))
                         (fn? collaboration-fitness-fn))
                       "The collaboration fitness function must be a function (or nil in oracle mode)."
                       {})
    (require-condition (not= id-a id-b)
                       "Cooperating species must have distinct :species-id values."
                       {:species-id id-a})
    (require-condition (boolean? final-evaluation?)
                       ":final-evaluation? must be a boolean." {})
    (require-condition (and (number? final-ratio) (pos? final-ratio) (<= final-ratio 1))
                       ":final-ratio must be greater than zero and no greater than one."
                       {:final-ratio final-ratio})
    (require-condition (or (nil? final-evaluation-fn) (fn? final-evaluation-fn))
                       ":final-evaluation-fn must be a function when supplied."
                       {})
    (require-condition (and (coll? monitors) (every? fn? monitors))
                       ":monitors must be a collection of functions."
                       {})
    (require-condition (contains? #{:balanced :cartesian :panel :oracle} mode)
                       "Unknown collaboration mode."
                       {:collaboration-mode mode :supported-modes #{:balanced :cartesian :panel :oracle}})
    (when (not= mode :oracle)
      (require-condition (not-any? #(contains? options %)
                                  [:oracle-fitness-fns :oracle-reference-metadata])
                         "Oracle options require :collaboration-mode :oracle." {}))
    (let [{:keys [credit-fn metadata] :as credit-config} (credit/resolve-options options)]
      (case mode
        :oracle (evolve-oracle species-a species-b generations options credit-config)
        :panel (evolve-panel species-a species-b generations collaboration-fitness-fn options credit-config)
        (let [initial (starting-populations species-a species-b options)]
          (loop [generation 0
                 population-a (get initial id-a)
                 population-b (get initial id-b)]
            (let [{:keys [populations collaborations]}
                  (evaluate-populations species-a species-b population-a population-b
                                        mode opponents collaboration-fitness-fn credit-fn generation)
                  state (merge metadata
                               {:generation generation :collaboration-mode mode
                                :populations populations
                                :collaborations collaborations})]
              (monitor! monitors state)
              (if (>= generation generations)
                (merge state
                       (final-collaborations species-a species-b populations final-ratio
                                             final-evaluation-fn collaboration-fitness-fn final-evaluation?))
                (recur (inc generation)
                       (advance-population (get populations id-a) species-a)
                       (advance-population (get populations id-b) species-b))))))))))
