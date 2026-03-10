(ns perf
  (:require
   [ttt.bot :as bot]
   [ttt.optim :as optim]))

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

;; 2.3s; 549,946 calls
#_(time
   (with-count
    [optim/minmax]
     (bot/minmax {:root-player-id :o
                  :board [nil nil nil
                          nil nil nil
                          nil nil nil]})))

;; ~25x improvement

;; 94ms; 18,238 calls
#_(time
   (with-count
     [optim/minmax-alpha-beta]
     (bot/minmax-ab {:root-player-id :o
                     :board [nil nil nil
                             nil nil nil
                             nil nil nil]})))

;; 243ms; 55,505 calls
#_(time
   (with-count
     [optim/minmax]
     (bot/minmax {:root-player-id :x
                  :board [nil nil nil
                          nil :o nil
                          nil nil nil]})))

;; ~20x improvement

;; 26ms; 2,610
#_(time
   (with-count
     [optim/minmax-alpha-beta]
     (bot/minmax-ab {:root-player-id :x
                     :board [nil nil nil
                             nil :o nil
                             nil nil nil]})))


;; ~6x improvement

;; 10 ms; 436
#_(time
   (with-count
     [optim/recur-minmax-alpha-beta-norm]
     (bot/minmax-ab-norm {:root-player-id :x
                          :board [nil nil nil
                                  nil :o nil
                                  nil nil nil]})))


#_(bot/minmax-ab-norm {:root-player-id :x
                       :board [nil nil :o
                               nil :o nil
                               :x nil nil]})
