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
    :or {history []}
    :as opts}]
  (if-let [result (->result state)]
    {:minmax result
     :history history}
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

(defn minmax-alpha-beta
  [{:keys [state
           history
           maximizing?
           ;; fn; takes state; returns moves
           ->next-moves
           ;; fn; takes state & move; returns state
           ->next-state
           ;; fn; given state, returns a score (int)
           ->result
           ;;
           alpha
           beta]
    :or {history []
         alpha ##-Inf
         beta ##Inf}
    :as opts}]
  (if-let [result (->result state)]
    {:minmax result
     :history history}
    (->> (->next-moves state)
         (reduce (fn [{:keys [alpha beta best-result] :as memo} move]
                   (let [child (minmax-alpha-beta
                                (assoc opts
                                       :maximizing? (not maximizing?)
                                       :history (conj history move)
                                       :state (->next-state state move)
                                       :alpha alpha
                                       :beta beta))]
                     (-> memo
                         (assoc :best-result
                                (if (or (nil? best-result)
                                        (if maximizing?
                                          (> (:minmax child)
                                             (:minmax best-result))
                                          (< (:minmax child)
                                             (:minmax best-result))))
                                  child
                                  best-result))
                         ((fn [m]
                            (if maximizing?
                              (update m :alpha max (:minmax child))
                              (update m :beta min (:minmax child)))))
                         ((fn [m]
                            (if (<= (:beta m) (:alpha m))
                              (reduced m)
                              m))))))
                 {:alpha alpha
                  :beta beta
                  :best-result nil})
         :best-result)))
