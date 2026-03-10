(ns ttt.hedron-bot
  (:require
   [ttt.hedron :as h]
   [ttt.hedron-map :as hm]
   [ttt.optim :as optim]))

(def Player
  [:enum 0 1])

(def Location
  [:vector-of :int :int :int])

(def State
  [:map
   [:current-player Player]
   [:board
    [:map-of Location
     [:map
      [:location Location]
      [:player [:maybe Player]]]]]])



(defn initial-state []
  {:current-player 1
   :board (->> (hm/points)
               (reduce
                (fn [memo point]
                  (assoc memo point
                         {:location point
                          :player nil #_(rand-nth [nil 1 0])}))
                {}))})

#_(initial-state)

{:current-player 1
 :board
 {[4 -10 -4] {:location [4 -10 -4]
              :player 1},
  [4 10 -4] {:location [4 10 -4]
             :player nil} ,,,}}

(defn state->allowable-moves
  [state]
  (->> state
       :board
       vals
       (filter
        (fn [{:keys [player]}]
          (nil? player)))
       (map :location)))


#_(state->allowable-moves (initial-state))

(defn minmax-ab [{:keys [root-player-id board]}]
  (optim/minmax-alpha-beta
   {:state (initial-state)
    :maximizing? true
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

(minmax-ab {:root-player-id :x
            :board [nil nil nil
                    nil :o nil
                    nil nil nil]})
