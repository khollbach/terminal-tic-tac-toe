(ns ttt.terminal
  (:require
   [clojure.string :as string]
   [ttt.bot :as bot]
   [ttt.game :as game]))

(defonce ->player-type
  ;; one of:
  ;; {:x :human :o :human}
  ;; {:x :human :o :bot}
  ;; {:x :bot :o :human}
  ;; {:x :bot :o :bot}
  (atom nil))

(defonce board
  (atom (game/initial-state)))

(def player->label
  {:x "✕"
   :o "○"})

(defn colorize [color s]
  (str "\u001b"
      (case color
        :gray "[38;5;240m"
        :red "[31m"
        :bg-gray "[100m")
        s "\u001b[0m"))

(defn ascii-board [board indices-to-highlight]
  (->> board
       (map-indexed vector)
       (partition 3)
       (map (fn [row]
              (str (string/join (colorize :gray "┃")
                                (map (fn [[index cell]]
                                       ((if (contains? indices-to-highlight index)
                                          (partial colorize :bg-gray)
                                          identity)
                                        (if (nil? cell)
                                          (colorize :red index)
                                          (player->label cell)))) row))
                   "\n")))
       (string/join (colorize :gray "━╋━╋━\n"))))

#_(ascii-board @board)

(defn handle-play! [index]
  (swap! board game/play-at index))

(defn print-state! []
  (println "")
  (println (ascii-board @board #{}))
  (println (player->label (game/current-player @board)) "to play."))

(defn handle-move! []
  (print-state!)
  (case (@->player-type (game/current-player @board))
    :bot
    (let [index (bot/optimal-play-bot @board)]
      (println "Bot plays at:" index)
      index)
    :human
    (do (println "Enter the cell to play at:")
        (print "> ")
        (flush)
        (parse-long (read-line)))))

(defn play! []
  (println "Ctrl-C to Quit")

  (println "How would you like to play?")
  (println "1 - Human v Human")
  (println "2 - Human v Bot")
  (println "3 - Bot   v Human")
  (println "4 - Bot   v Bot")
  (print "> ")
  (flush)
  (loop [index (parse-long (read-line))]
    (if (contains? #{1 2 3 4} index)
      (reset! ->player-type (case index
                              1 {:o :human :x :human}
                              2 {:o :human :x :bot}
                              3 {:o :bot :x :human}
                              4 {:o :bot :x :bot}))
      (do (println "COME AGAIN?")
          (print "> ")
          (flush)
          (recur (parse-long (read-line))))))

  (loop [index (handle-move!)]
    (cond
      (contains? (game/allowable-play-indices @board) index)
      (do (handle-play! index)
          (let [{:keys [result player indices]} (game/end-result @board)]
            (case result
              :result/winner
              (do
                (println "")
                (println (ascii-board @board (set indices)))
                (println (player->label player) "WINS!"))

              :result/tie
              (println "IT'S A TIE!")

              ;; else
              (recur (handle-move!)))))
      :else
      (do
        (println "")
        (println "COME AGAIN?")
        (recur (handle-move!))))))
