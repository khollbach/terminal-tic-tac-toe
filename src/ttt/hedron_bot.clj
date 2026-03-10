(ns ttt.hedron-bot
  (:require
   [ttt.hedron :as h]
   [ttt.hedron-map :as hm]
   [ttt.optim :as optim]
   [com.rpl.specter :as x]))

(def Player
  [:enum 0 1])

(def Location
  [:vector-of :int :int :int])

(def State
  [:map
   [:player Player]
   [:spots
    [:map-of Location
     [:map
      [:location Location]
      [:player [:maybe Player]]]]]])



(defn initial-state []
  {:player 1
   :spots (->> (hm/points)
               (reduce
                (fn [memo point]
                  (assoc memo point
                         {:location point
                          :player (rand-nth [nil 1 0])}))
                {}))})

{:player 1
 :spots
 {[4 -10 -4] {:location [4 -10 -4]
              :player 1},
  [4 10 -4] {:location [4 10 -4]
             :player nil}}}

(defn state->allowable-moves
  [state]
  (->> state
       :spots
       vals
       (filter
        (fn [{:keys [player]}]
          (nil? player)))
       (map :location)))

(defn state->game-over?
  [state]
  (->> state
       state->allowable-moves
       empty?))

(defn minmax-ab [{:keys [root-player-id state]}]
  (optim/minmax-alpha-beta
   {:state state
    :iterations-left 10000
    :maximizing? true
    :->next-moves state->allowable-moves
    :->next-state h/play-in-spot
    :->result (fn [state]
                (when (state->game-over? state)
                  (-
                   (h/get-player-score state root-player-id)
                   (h/get-player-score state (- 1 root-player-id)))))}))

#_(time (minmax-ab {:root-player-id 0
            :state (initial-state)}))

(->> (initial-state)
     (x/setval [:spots x/MAP-VALS :player] 0)
     (x/setval [:spots (x/keypath [4 10 -4]) :player] nil)
     (x/setval [:spots (x/keypath [-4 10 -4]) :player] nil)
     (x/setval [:spots (x/keypath [-4 10 4]) :player] 1)
     )

#_(time (minmax-ab {:root-player-id 1
                    :state (->> (initial-state)
                                (x/setval [:spots x/MAP-VALS :player] 0)
                                (x/setval [:spots (x/keypath [4 10 -4]) :player] nil)
                                (x/setval [:spots (x/keypath [-4 10 -4]) :player] nil)
                                (x/setval [:spots (x/keypath [-4 10 4]) :player] 1))}))

#_(defn )
