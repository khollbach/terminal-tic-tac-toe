(ns ttt.optim)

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
  [{:keys [state
           history
           maximizing?
           ;; fn; takes state; returns moves
           ->next-moves
           ;; fn; takes state & move; returns state
           ->next-state
           ;; fn; given state, returns a score (int)
           ->result]
    :as opts}]
  (if-let [result (->result state)]
    {:history history
     :minmax result}
    (let [moves (->> (->next-moves state)
                     (map (fn [move]
                            (minmax (assoc opts
                                           :maximizing? (not maximizing?)
                                           :history (conj history move)
                                           :state (->next-state state move))))))]
      {:minmax (if maximizing?
                 (apply max (map :minmax moves))
                 (apply min (map :minmax moves)))
       :history (->> moves
                     (sort-by (fn [m]
                                [(:minmax m)
                                 (- (count (:history m)))]))
                     last
                     :history)})))
