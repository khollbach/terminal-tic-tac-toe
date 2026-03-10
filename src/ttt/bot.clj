(ns ttt.bot
  (:require
   [ttt.game :as game]
   [ttt.optim :as optim]
   [hyperfiddle.rcf :as rcf]))

(defn random-play-bot [board]
  (rand-nth (vec (game/allowable-play-indices board))))

#_(random-play-bot
    [:x nil nil
     nil nil nil
     nil nil nil])

(rcf/tests
 (random-play-bot
  [:x :x :x
   :x :x :x
   :x :x nil])
 := 8)

(defn minmax
  [{:keys [root-player-id board]}]
  (optim/minmax
   {:state board
    :maximizing? (= root-player-id (game/current-player board))
    :->next-moves game/allowable-play-indices
    :->next-state game/play-at
    :->result (fn [board]
                (when-let [result (game/end-result board)]
                  (cond
                    (= :result/tie (:result result))
                    0
                    (and (= :result/winner (:result result))
                         (= root-player-id (:player result)))
                    1
                    :else
                    -1)))}))


(rcf/tests

 ;; 0 1 2
 ;; 3 4 5
 ;; 6 7 8

 "A - go for the win, don't be distracted by the defense"
 (minmax {:root-player-id :o
          :board [nil nil nil
                  :o :o nil
                  :x :x nil]})
 :=
 {:minmax 1
  :history [5]}

 "B - go for the win"
 (minmax {:root-player-id :o
          :board [:x nil nil
                  :o :o nil
                  :x nil nil]})
 :=
 {:minmax 1
  :history [5]}

 "C - eventually win, but defend!"
 (minmax {:root-player-id :o
          :board [:o nil nil
                  nil nil :o
                  :x :x nil]})
 :=
 {:minmax 1
  :history [8 _ _]}

 "D - eventual win, but defend!"
 (minmax {:root-player-id :o
          :board [nil :o nil
                  :o nil nil
                  :x :x nil]})
 :=
 {:minmax _
  :history [8 _ _ _ _]}

 "E - losing position, but still defend"
 (minmax {:root-player-id :o
          :board [:o nil nil
                  :o nil nil
                  :x :x nil]})
 :=
 {:minmax -1
  :history [8 _ _]})

(defn minmax-ab [{:keys [root-player-id board]}]
  (optim/minmax-alpha-beta
   {:state board
    :maximizing? (= root-player-id (game/current-player board))
    :->next-moves game/allowable-play-indices
    :->next-state game/play-at
    :->result (fn [board]
                (when-let [result (game/end-result board)]
                  (cond
                    (= :result/tie (:result result))
                    0
                    (and (= :result/winner (:result result))
                         (= root-player-id (:player result)))
                    1
                    :else
                    -1)))}))

(def ^:private symmetry-permutations
  ;; 0 1 2
  ;; 3 4 5
  ;; 6 7 8
  [[0 1 2 3 4 5 6 7 8]   ;; identity
   [6 3 0 7 4 1 8 5 2]   ;; 90° clockwise
   [8 7 6 5 4 3 2 1 0]   ;; 180°
   [2 5 8 1 4 7 0 3 6]   ;; 270° clockwise
   [6 7 8 3 4 5 0 1 2]   ;; horizontal flip
   [2 1 0 5 4 3 8 7 6]   ;; vertical flip
   [0 3 6 1 4 7 2 5 8]   ;; main diagonal transpose
   [8 5 2 7 4 1 6 3 0]]) ;; anti-diagonal transpose

(defn- apply-permutation [board perm]
  (mapv board perm))

(defn variations [board]
  (map (fn [perm]
         (apply-permutation board perm))
       symmetry-permutations))

(defn normalize [board]
  (->> (variations board)
       sort
       first))

(normalize [nil :x nil
            nil :o nil
            nil nil nil])

(defn minmax-ab-norm [{:keys [root-player-id board]}]
  (optim/minmax-alpha-beta-norm
   {:state board
    :maximizing? (= root-player-id (game/current-player board))
    :->normalize normalize
    :->next-moves game/allowable-play-indices
    :->next-state game/play-at
    :->result (fn [board]
                (when-let [result (game/end-result board)]
                  (cond
                    (= :result/tie (:result result))
                    0
                    (and (= :result/winner (:result result))
                         (= root-player-id (:player result)))
                    1
                    :else
                    -1)))}))

(rcf/tests
 ;; minmax-ab may seem to behave "suboptimally" when it knows it will win or lose
 ;; but to explore other branches is wasteful

 "tie"
 (minmax-ab {:root-player-id :x
             :board [nil nil nil
                     nil :o nil
                     nil nil nil]})
 := {:minmax 0
     :history _}

 "win"
 (minmax-ab {:root-player-id :o
             :board [:x nil nil
                     :o :o nil
                     :x nil nil]})
 := {:minmax 1
     :history _}

 "loss"
 (minmax-ab {:root-player-id :o
             :board [:o nil nil
                     :o nil nil
                     :x :x nil]})
 := {:minmax -1
     :history _})

(defn minmax-play-bot
  [board]
  (if (every? nil? board)
    ;; slow for the initial position, so play randomly
    (random-play-bot board)
    (let [{:keys [minmax history]} (minmax {:root-player-id (game/current-player board)
                                            :board board})]
      (cond
        (= minmax 1)
        (println "I'm going to win!")

        (= minmax -1)
        (println "I'm going to lose!")

        :else
        (println "Looks even..."))
      (first history))))

(defn minmax-ab-play-bot
  [board]
  (let [{:keys [minmax history]} (minmax-ab-norm {:root-player-id (game/current-player board)
                                                  :board board})]
    (cond
      (= minmax 1)
      (println "I'm going to win!")

      (= minmax -1)
      (println "I'm going to lose!")

      :else
      (println "Looks even..."))
    (first history)))

(defn minmax-ab-norm-play-bot
  [board]
  (minmax-ab-norm {:root-player-id (game/current-player board)
                   :board board}))

(def optimal-play-bot minmax-ab-norm-play-bot)

