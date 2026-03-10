(ns ttt.optim
  (:require
   [clojure.core.cache.wrapped :as c]))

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
           beta
           ;;
           iterations-left]
    :or {history []
         alpha ##-Inf
         beta ##Inf
         iterations-left 3}
    :as opts}]
  (if (zero? iterations-left)
    (throw (ex-info "ran out of iterations"
                    {:state state
                     :history history}))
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
                                         :beta beta
                                         :iterations-left (dec iterations-left)))]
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
           :best-result))))

(defmacro memoize-fn
  "Produces a memoized anonymous function that can recursively call itself."
  [fn-name & fn-args]
  `(with-local-vars
    [~fn-name (memoize
               (fn ~@fn-args))]
     (.bindRoot ~fn-name @~fn-name)
     @~fn-name))

(defn recur-minmax-alpha-beta-norm
  [{:keys [state
           maximizing?
           ;; fn; takes state; returns moves
           ->next-moves
           ;; fn; takes state & move; returns state
           ->next-state
           ;; fn; given state, returns a score (int)
           ->result
           ;; fn; given state, returns a normalized state
           ->normalize
           ;;
           alpha
           beta
           state-cache]
    :or {alpha ##-Inf
         beta ##Inf
         state-cache (c/basic-cache-factory {})
         ->normalize identity}
    :as opts}]
  (let [state (->normalize state)]
    (c/lookup-or-miss
     state-cache
     [state alpha beta] ;; CAN IMPROVE
     (fn [_state]
       (if-let [result (->result state)]
         result
         (->> (->next-moves state)
              (reduce (fn [{:keys [alpha beta best-minmax] :as memo} move]
                        (let [child-minmax (recur-minmax-alpha-beta-norm
                                            (assoc opts
                                                   :maximizing? (not maximizing?)
                                                   :state (->next-state state move)
                                                   :alpha alpha
                                                   :beta beta))]
                          (-> memo
                              (assoc :best-minmax
                                     (if (nil? best-minmax)
                                       child-minmax
                                       ((if maximizing? max min)
                                        child-minmax
                                        best-minmax)))
                              ((fn [m]
                                 (if maximizing?
                                   (update m :alpha max child-minmax)
                                   (update m :beta min child-minmax))))
                              ((fn [m]
                                 (if (<= (:beta m) (:alpha m))
                                   (reduced m)
                                   m))))))
                      {:alpha alpha
                       :beta beta
                       :best-minmax nil})
              :best-minmax))))))

(defn minmax-alpha-beta-norm
  [{:keys [state ->next-state ->next-moves] :as opts}]
  (let [state-cache (c/basic-cache-factory {})
        minmax (recur-minmax-alpha-beta-norm
                (assoc opts
                       :state state
                       :state-cache state-cache))]
    (->> (->next-moves state)
         (some (fn [move]
                 (when (= minmax (recur-minmax-alpha-beta-norm
                                  (assoc opts
                                         :maximizing? (not (:maximizing? opts))
                                         :state (->next-state state move)
                                         :state-cache state-cache)))
                   move))))))
