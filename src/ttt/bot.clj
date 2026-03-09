(ns ttt.bot
  (:require
   [ttt.game :as game]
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

(defonce call-count (atom 0))

(defn minmax
  [root-id indexes board]
  (swap! call-count inc)
  (let [moves (->> (game/allowable-play-indices board)
                   (map (fn [our-index]
                          (let [board' (game/play-at board our-index)
                                indexes' (conj indexes our-index)
                                result (game/end-result board')]
                            (if (nil? result)
                              (minmax root-id indexes' board')
                              {:indexes indexes'
                               :minmax (cond
                                         (= :result/tie (:result result))
                                         0
                                         (and (= :result/winner (:result result))
                                              (= root-id (:player result)))
                                         1
                                         :else
                                         -1)})))))]
    {:minmax (if (= root-id (game/current-player board))
               (apply max (map :minmax moves))
               (apply min (map :minmax moves)))
     :indexes (->> moves
                   (sort-by (fn [m]
                              [(:minmax m)
                               (- (count (:indexes m)))]))
                   last
                   :indexes)}))

(rcf/tests

 ;; 0 1 2
 ;; 3 4 5
 ;; 6 7 8

 "A - go for the win, don't be distracted by the defense"
 (minmax :o [] [nil nil nil
                :o :o nil
                :x :x nil])
 :=
 {:minmax 1
  :indexes [5]}

 "B - go for the win"
 (minmax :o [] [:x nil nil
                :o :o nil
                :x nil nil])
 :=
 {:minmax 1
  :indexes [5]}

 "C - eventually win, but defend!"
 (minmax :o [] [:o nil nil
                nil nil :o
                :x :x nil])
 :=
 {:minmax 1
  :indexes [8 _ _]}

 "D - eventual win, but defend!"
 (minmax :o [] [nil :o nil
                :o nil nil
                :x :x nil])
 :=
 {:minmax _
  :indexes [8 _ _ _ _]}

 "E - losing position, but still defend"
 (minmax :o [] [:o nil nil
                :o nil nil
                :x :x nil])
 :=
 {:minmax -1
  :indexes [8 _ _]})


(defn minmax-alpha-beta
  [root-player-id indexes board alpha beta]
  (swap! call-count inc)
  (let [maximizing? (= root-player-id (game/current-player board))
        result (->> (game/allowable-play-indices board)
                    (reduce (fn [{:keys [alpha beta best] :as memo} our-index]
                              (let [board' (game/play-at board our-index)
                                    indexes' (conj indexes our-index)
                                    game-result (game/end-result board')
                                    child (if (nil? game-result)
                                            (minmax-alpha-beta root-player-id
                                                               indexes'
                                                               board'
                                                               alpha
                                                               beta)
                                            {:indexes indexes'
                                             :minmax (cond
                                                       (= :result/tie (:result game-result))
                                                       0
                                                       (and (= :result/winner (:result game-result))
                                                            (= root-player-id (:player game-result)))
                                                       1
                                                       :else
                                                       -1)})
                                    new-best (if (or (nil? best)
                                                     (if maximizing?
                                                       (> (:minmax child) (:minmax best))
                                                       (< (:minmax child) (:minmax best))))
                                               child
                                               best)]
                                (-> memo
                                    (assoc :best new-best)
                                    ((fn [m]
                                       (if maximizing?
                                         (update m :alpha max (:minmax child))
                                         (update m :beta min (:minmax child)))))
                                    ((fn [m]
                                       (if (<= (:beta m) (:alpha m))
                                         (reduced m)
                                         m))))))
                            {:best nil
                             :alpha alpha
                             :beta beta}))]
    (:best result)))

(defn minmax-ab [root-id indexes board]
  (minmax-alpha-beta root-id indexes board ##-Inf ##Inf))

(rcf/tests
 ;; minmax-ab may seem to behave "suboptimally" when it knows it will win or lose
 ;; but to explore other branches is wasteful

 "tie"
 (minmax-ab :x [] [nil nil nil
                   nil :o nil
                   nil nil nil])
 := {:minmax 0
     :indexes _}

 "win"
 (minmax-ab :o [] [:x nil nil
                   :o :o nil
                   :x nil nil])
 := {:minmax 1
     :indexes _}

 "loss"
 (minmax-ab :o [] [:o nil nil
                   :o nil nil
                   :x :x nil])
 := {:minmax -1
     :indexes _})

(deref call-count)

(reset! call-count 0)

;; 2.2s; 294,778 calls
#_(time (minmax :o [] [nil nil nil
                       nil nil nil
                       nil nil nil]))

;; ~25x improvement

;; 94ms; 10,882 calls
#_(time (minmax-ab :o [] [nil nil nil
                          nil nil nil
                          nil nil nil]))


;; 328ms; 29,663 calls
#_(time (minmax :x [] [nil nil nil
                       nil :o nil
                       nil nil nil]))

;; ~20x improvement

;; 26ms; 1554
#_(time (minmax-ab :x [] [nil nil nil
                          nil :o nil
                          nil nil nil]))





(defn minmax-play-bot
  [board]
  (if (every? nil? board)
    ;; slow for the initial position, so play randomly
    (random-play-bot board)
    (let [{:keys [minmax indexes]} (minmax (game/current-player board)
                                           []
                                           board)]
      (cond
        (= minmax 1)
        (println "I'm going to win!")

        (= minmax -1)
        (println "I'm going to lose!")

        :else
        (println "Looks even..."))
      (first indexes))))


(defn minmax-ab-play-bot
  [board]
  (let [{:keys [minmax indexes]} (minmax-ab (game/current-player board)
                                            []
                                            board)]
    (cond
      (= minmax 1)
      (println "I'm going to win!")

      (= minmax -1)
      (println "I'm going to lose!")

      :else
      (println "Looks even..."))
    (first indexes)))

(def optimal-play-bot minmax-ab-play-bot)

