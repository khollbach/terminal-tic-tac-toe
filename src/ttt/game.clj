(ns ttt.game
  (:require
   [hyperfiddle.rcf :as rcf]))

(defn initial-state
  []
  [nil nil nil
   nil nil nil
   nil nil nil])

(defn current-player
  [state]
  (if (even? (count (filter nil? state)))
    :x
    :o))

(defn allowable-play-indices [state]
  (->> state
       (map-indexed vector)
       (keep (fn [[i cell]]
              (when (nil? cell)
                i)))
       set))

(rcf/tests
 (allowable-play-indices (initial-state))
 := (set (range 0 9)))

(defn can-play-at? [state index]
  (nil? (get state index)))

(defn winner [state]
  ;; 0 1 2
  ;; 3 4 5
  ;; 6 7 8
  (->> [[0 1 2] [3 4 5] [6 7 8] ;; horizontal lines
        [0 3 6] [1 4 7] [2 5 8] ;; vertical lines
        [0 4 8] [2 4 6] ;; diagonal lines
        ]
       (some (fn [indices]
               (let [cells (map state indices)]
                 (when (and (apply = cells)
                            (some? (first cells)))
                   {:player (first cells)
                    :indices indices}))))))

(rcf/tests
 (winner (initial-state)) := nil
 (winner [:x :x :x nil nil nil nil nil nil]) := {:player :x
                                                 :indices [0 1 2]})

(defn tie? [state]
  (empty? (allowable-play-indices state)))

(defn end-result [state]
  (or (when-let [w (winner state)]
        (assoc w :result :result/winner))
      (when (tie? state) {:result :result/tie})))

(rcf/tests
 (end-result (initial-state)) := nil
 (end-result [:x :x :x nil nil nil nil nil nil]) := {:result :result/winner
                                                     :player :x
                                                     :indices [0 1 2]}
 (end-result [:x :x :o
              :o :o :x
              :x :o :o]) := {:result :result/tie})

(defn play-at
  [state index]
  {:pre [(can-play-at? state index)]}
  (assoc state index (current-player state)))

