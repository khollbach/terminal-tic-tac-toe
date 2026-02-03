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

(defn minmax
  [root-id indexes board]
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

 ;; go for the win, don't be distracted by the defense
 (minmax :o [] [nil nil nil
                :o :o nil
                :x :x nil])
 :=
 {:minmax 1
  :indexes [5]}

 ;; go for the win
 (minmax :o [] [:x nil nil
                :o :o nil
                :x nil nil])
 :=
 {:minmax 1
  :indexes [5]}

 ;; eventually win, but defend!
 (minmax :o [] [:o nil nil
                nil nil :o
                :x :x nil])
 :=
 {:minmax 1
  :indexes [8 _ _]}

 ;; eventual win, but defend!
 (minmax :o [] [nil :o nil
                :o nil nil
                :x :x nil])
 :=
 {:minmax _
  :indexes [8 _ _ _ _]}


 ;; losing position, but still defend
 (minmax :o [] [:o nil nil
                :o nil nil
                :x :x nil])
 :=
 {:minmax -1
  :indexes [8 _ _]}


 #_(minmax :o [] [nil nil nil
                  nil nil nil
                  nil nil nil])
 )


(defn optimal-play-bot
  [board]
  (if (every? nil? board)
    ;; slow for the initial position, so play randomly
    (random-play-bot board)
    (let [{:keys [minmax indexes]} (minmax (game/current-player board) [] board)]
      (cond
        (= minmax 1)
        (println "I'm going to win!")

        (= minmax -1)
        (println "I'm going to lose!")

        :else
        (println "Looks even..."))
      (first indexes))))


