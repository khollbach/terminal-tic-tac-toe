(ns ttt.hedron-map)

(def player-colors
  [{:str "#4DBCE9"
    :int 0x4DBCE9
    :txt "Blue"}
   {:str "#D1E751"
    :int 0xD1E751
    :txt "Yellow"}])

(def a 10)
(def b 4)

(defn points []
  (let [a a
        b b
        -a (* -1 a)
        -b (* -1 b)]
    [
     ; +x
     [ a  b  b]
     [ a  b -b]
     [ a -b -b]
     [ a -b  b]

     ; +y
     [ b  a -b]
     [ b  a  b]
     [-b  a -b]
     [-b  a  b]

     ; +z
     [ b  b  a]
     [ b -b  a]
     [-b  b  a]
     [-b -b  a]

     ; -x
     [-a -b  b]
     [-a  b  b]
     [-a  b -b]
     [-a -b -b]

     ; -y
     [ b -a  b]
     [ b -a -b]
     [-b -a  b]
     [-b -a -b]

     ; -z
     [ b -b -a]
     [ b  b -a]
     [-b -b -a]
     [-b  b -a]

     ]))

(defn rings []
  (mapv (fn [x]
          (mapv
            (fn [y] (* y b)) x))
        [[+1 0 0]
         [-1 0 0]
         [0 +1 0]
         [0 -1 0]
         [0 0 +1]
         [0 0 -1]]))

(defn points-in-ring [ring]
  ; ex. ring: [4 0 0]
  (let [axis (cond
               (not= 0 (ring 0)) 0
               (not= 0 (ring 1)) 1
               (not= 0 (ring 2)) 2)]
    (->> (points)
         (filter (fn [point]
                   (= (point axis) (ring axis))))
         (sort-by (fn [point]
                    (let [pts (map (fn [i]
                                 (point i))
                               (disj #{0 1 2} axis))]
                    (Math/atan2
                      (first pts) (last pts)))))
         vec)))

(defn rings-from-point [point]
  (->> (rings)
       (filter (fn [ring]
                 (or (= (point 0) (ring 0))
                     (= (point 1) (ring 1))
                     (= (point 2) (ring 2)))))))


(defn rotate-to-start-at
  "Given a list of items that contains item, returns a list of items starting with item, with preceding items moved to the end of the list.

  ex:
  (rotate-to-start-at [1 2 3 4 5] 3)
  => [3 4 5 1 2]"
  [items item]
  (let [[start end] (split-with (complement #{item}) items)]
    (concat end start)))
