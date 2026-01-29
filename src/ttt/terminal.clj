(ns ttt.terminal
  (:require
   [clojure.string :as string]
   [ttt.game :as game]))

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
  (swap! board game/play-at (parse-long index)))

(defn print-state! []
  (println "")
  (println (ascii-board @board #{}))
  (println (player->label (game/current-player @board)) "to play; enter the cell to play at:")
  (print "> ")
  (flush)
  (read-line))

(defn play! []
  (println "Ctrl-C to Quit")

  (loop [input (print-state!)]
    (cond
      (contains? (game/allowable-play-indices @board) (parse-long input))
      (do (handle-play! input)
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
              (recur (print-state!)))))
      :else
      (do
        (println "")
        (println "COME AGAIN?")
        (recur (print-state!))))))
