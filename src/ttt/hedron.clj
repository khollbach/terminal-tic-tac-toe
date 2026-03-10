(ns ttt.hedron
  (:require
    [ttt.hedron-map :as hedron.map]))

; GETTERS

(defn get-player [state]
  (get-in state [:player]))

(defn get-enemy [state]
  (if (= 0 (get-player state))
    1
    0))

(defn get-spots [state]
  (get-in state [:spots]))

(defn get-player-score [state player]
  (->> (state :spots)
       vals
       (filter (fn [spot]
                 (= player (spot :player))))
       count))

(defn get-spot-at-position [state position]
  (get-in state [:spots position]))

(defn spot-empty? [state position]
  (nil? (:player (get-spot-at-position state position))))

; SETTERS

(defn set-spot-for-player [state position player]
  (assoc-in state [:spots position :player] player))

(defn maybe-flip-spots [state position]
  (let [player (get-player state)
        enemy (get-enemy state)
        ;; rings - points for the two rings that intersect the given point (position)
        ;;         starting with the given point (which is then removed)
        rings (->> (hedron.map/rings-from-point position)
                   (map hedron.map/points-in-ring)
                   (map (fn [points]
                          (hedron.map/rotate-to-start-at points position)))
                   (map rest))
        ;; create four lines from the two rings, to check each direction
        four-lines [(first rings)
                    (last rings)
                    (reverse (first rings))
                    (reverse (last rings))]
        ;; if playing with the 'single point can flip entire enemy ring' rule, add the current-position at end
        four-lines (if (contains? (:db/rules state)
                                  :rule/single-flip-rule)
                     (map (fn [line]
                            (concat line [position])) four-lines)
                     four-lines)
        spots-to-flip (->> four-lines
                           (map (fn [line]
                                  (map (fn [position]
                                         (get-spot-at-position state position))
                                       line)))
                           ;; the current played spot was at the front of the list
                           ;; if the line starts with enemy-spots followed immediately
                           ;; the current player's spot, flip the enemy-spots
                           (mapcat (fn [line]
                                     (let [[enemy-spots other-spots] (split-with (fn [spot]
                                                                                   (= enemy (:player spot))) line)]
                                       (if (= player (:player (first other-spots)))
                                         enemy-spots
                                         []))))
                           set)]
    (reduce
      (fn [state spot]
        (assoc-in state [:spots (spot :location) :player] player))
      state
      spots-to-flip)))

(defn set-new-player [state player]
  (update-in state [:player] (fn [p]
                               (if (= p 0) 1 0))))

(defn play-in-spot [state position]
  (let [player (get-player state)]
    (if (spot-empty? state position)
      (-> state
          (set-spot-for-player position player)
          (maybe-flip-spots position)
          (set-new-player player))
      state)))
