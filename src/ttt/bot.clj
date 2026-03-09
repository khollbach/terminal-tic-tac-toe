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

(defmacro with-count [fns & body]
  (let [cnt (gensym "cnt")]
    `(let [~cnt (atom 0)]
       (with-redefs [~@(->> fns
                            (mapcat (fn [f]
                                      [f `(let [orig# ~f]
                                            (fn [& args#]
                                              (swap! ~cnt inc)
                                              (apply orig# args#)))])))]
         (let [result# (do ~@body)]
           (println "Call count:" @~cnt)
           result#)))))

(defn minmax
  [{:keys [root-player-id indexes board]}]
  (if-let [result (game/end-result board)]
    {:indexes indexes
     :minmax (cond
               (= :result/tie (:result result))
               0
               (and (= :result/winner (:result result))
                    (= root-player-id (:player result)))
               1
               :else
               -1)}
    (let [moves (->> (game/allowable-play-indices board)
                     (map (fn [our-index]
                            (minmax {:root-player-id root-player-id
                                     :indexes (conj indexes our-index)
                                     :board (game/play-at board our-index)}))))]
      {:minmax (if (= root-player-id (game/current-player board))
                 (apply max (map :minmax moves))
                 (apply min (map :minmax moves)))
       :indexes (->> moves
                     (sort-by (fn [m]
                                [(:minmax m)
                                 (- (count (:indexes m)))]))
                     last
                     :indexes)})))


(rcf/tests

 ;; 0 1 2
 ;; 3 4 5
 ;; 6 7 8

 "A - go for the win, don't be distracted by the defense"
 (minmax {:root-player-id :o
          :indexes []
          :board [nil nil nil
                  :o :o nil
                  :x :x nil]})
 :=
 {:minmax 1
  :indexes [5]}

 "B - go for the win"
 (minmax {:root-player-id :o
          :indexes []
          :board [:x nil nil
                  :o :o nil
                  :x nil nil]})
 :=
 {:minmax 1
  :indexes [5]}

 "C - eventually win, but defend!"
 (minmax {:root-player-id :o
          :indexes []
          :board [:o nil nil
                  nil nil :o
                  :x :x nil]})
 :=
 {:minmax 1
  :indexes [8 _ _]}

 "D - eventual win, but defend!"
 (minmax {:root-player-id :o
          :indexes []
          :board [nil :o nil
                  :o nil nil
                  :x :x nil]})
 :=
 {:minmax _
  :indexes [8 _ _ _ _]}

 "E - losing position, but still defend"
 (minmax {:root-player-id :o
          :indexes []
          :board [:o nil nil
                  :o nil nil
                  :x :x nil]})
 :=
 {:minmax -1
  :indexes [8 _ _]})

(defn minmax-alpha-beta
  [{:keys [root-player-id indexes board alpha beta]}]
  (if-let [result (game/end-result board)]
    {:indexes indexes
     :minmax (cond
               (= :result/tie (:result result))
               0
               (and (= :result/winner (:result result))
                    (= root-player-id (:player result)))
               1
               :else
               -1)}
    (let [maximizing? (= root-player-id (game/current-player board))
          result (->> (game/allowable-play-indices board)
                      (reduce (fn [{:keys [alpha beta best] :as memo} our-index]
                                (let [child (minmax-alpha-beta {:root-player-id root-player-id
                                                                :indexes (conj indexes our-index)
                                                                :board (game/play-at board our-index)
                                                                :alpha alpha
                                                                :beta beta})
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
      (:best result))))

(defn minmax-ab [{:keys [root-player-id indexes board]}]
  (minmax-alpha-beta {:root-player-id root-player-id
                      :indexes indexes
                      :board board
                      :alpha ##-Inf
                      :beta ##Inf}))

(rcf/tests
 ;; minmax-ab may seem to behave "suboptimally" when it knows it will win or lose
 ;; but to explore other branches is wasteful

 "tie"
 (minmax-ab {:root-player-id :x
             :indexes []
             :board [nil nil nil
                     nil :o nil
                     nil nil nil]})
 := {:minmax 0
     :indexes _}

 "win"
 (minmax-ab {:root-player-id :o
             :indexes []
             :board [:x nil nil
                     :o :o nil
                     :x nil nil]})
 := {:minmax 1
     :indexes _}

 "loss"
 (minmax-ab {:root-player-id :o
             :indexes []
             :board [:o nil nil
                     :o nil nil
                     :x :x nil]})
 := {:minmax -1
     :indexes _})

;; 2.3s; 549,946 calls
#_(time
   (with-count [minmax]
     (minmax {:root-player-id :o
              :indexes []
              :board [nil nil nil
                      nil nil nil
                      nil nil nil]})))

;; ~25x improvement

;; 94ms; 18,238 calls
#_(time
   (with-count [minmax-alpha-beta]
     (minmax-ab {:root-player-id :o
                 :indexes []
                 :board [nil nil nil
                         nil nil nil
                         nil nil nil]})))

;; 243ms; 55,505 calls
#_(time
   (with-count [minmax]
     (minmax {:root-player-id :x
              :indexes []
              :board [nil nil nil
                      nil :o nil
                      nil nil nil]})))

;; ~20x improvement

;; 26ms; 2,610
#_(time
   (with-count [minmax-alpha-beta]
     (minmax-ab {:root-player-id :x
                 :indexes []
                 :board [nil nil nil
                         nil :o nil
                         nil nil nil]})))

(defn minmax-play-bot
  [board]
  (if (every? nil? board)
    ;; slow for the initial position, so play randomly
    (random-play-bot board)
    (let [{:keys [minmax indexes]} (minmax {:root-player-id (game/current-player board)
                                            :indexes []
                                            :board board})]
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
  (let [{:keys [minmax indexes]} (minmax-ab {:root-player-id (game/current-player board)
                                             :indexes []
                                             :board board})]
    (cond
      (= minmax 1)
      (println "I'm going to win!")

      (= minmax -1)
      (println "I'm going to lose!")

      :else
      (println "Looks even..."))
    (first indexes)))

(def optimal-play-bot minmax-ab-play-bot)

