(ns arena.game
  (:require [clojure.string :as str]))

(def board
  ["#######################"
   "#.....................#"
   "#....##..........##...#"
   "#....##....##....#....#"
   "#.......##.##.........#"
   "#.##....#.............#"
   "#.##..........##......#"
   "#..............#......#"
   "#.........##........#.#"
   "#.........#....##..##.#"
   "#..............#......#"
   "#......##.............#"
   "#......#..............#"
   "#.....................#"
   "#######################"])

(def ids ["you" "fox" "ivy" "max"])
(def spawn {"you" [2 7 100] "fox" [20 2 50] "ivy" [20 7 50] "max" [20 12 50]})
(def initial {:actors spawn :phase "ready" :wins 0 :losses 0 :timers {}})
(def directions {"вверх" [0 -1] "вниз" [0 1] "влево" [-1 0] "вправо" [1 0]})

(defn snapshot [{:keys [phase wins losses actors]}]
  (str/join " " (concat ["state" phase wins losses]
                        (mapcat #(cons % (actors %)) ids))))

(defn occupant [actors pos]
  (some (fn [[id [x y hp]]] (when (and (pos? hp) (= pos [x y])) id)) actors))

(defn floor? [[x y]] (= \. (get-in board [y x])))

;; Trace from cell centre to cell centre, stopping at the first obstacle.
(defn trace-ray [actors [x y] [tx ty]]
  (let [dx (- tx x) dy (- ty y)
        n (* 8 (max (abs dx) (abs dy)))]
    (loop [i 1 last-pos [x y]]
      (if (> i n) [last-pos nil]
          (let [p [(Math/round (+ (double x) (/ (* i dx) (double n))))
                   (Math/round (+ (double y) (/ (* i dy) (double n))))]
                hit (occupant actors p)]
            (cond (not (floor? p)) [last-pos nil]
                  (and (not= p [x y]) hit) [p hit]
                  :else (recur (inc i) p)))))))

(defn finish [{:keys [actors] :as s}]
  (cond (zero? (last (actors "you"))) (-> s (assoc :phase "lost") (update :losses inc))
        (every? #(zero? (last (actors %))) (rest ids))
        (-> s (assoc :phase "won") (update :wins inc))
        :else s))

(defn shoot [s id pos target now]
  (let [[[u v] victim] (trace-ray (:actors s) pos target)
        human (= id "you")
        hurt? (and victim (not= human (= victim "you")))
        next-state (assoc-in s [:timers id :fire] (+ now (if human 190 940)))]
    [(if hurt?
       (finish (update-in next-state [:actors victim 2] #(max 0 (- % (if human 25 12)))))
       next-state)
     [(str/join " " ["beam" id (first pos) (second pos) u v (if hurt? victim "-")])]]))

(defn parse-command [line]
  (let [s (-> line str/trim str/lower-case (str/replace #"[.!?]+$" ""))]
    (or ({"начать раунд" [:start] "покажи карту" [:map] "покажи состояние" [:look]
          "поставь на паузу" [:pause] "продолжить игру" [:resume]
          "помощь" [:help] "help" [:help]} s)
        (when-let [[_ d] (re-matches #"(?:иди|шагни) (вверх|вниз|влево|вправо)" s)]
          [:move (directions d)])
        (when-let [[_ x y] (re-matches #"стреляй в (\d{1,2}) (\d{1,2})" s)]
          [:fire [(parse-long x) (parse-long y)]])
        (when-let [[_ msg] (re-matches #"скажи (.{1,80})" s)] [:chat msg]))))

;; Pure transition. Events are delivered only after STM commits.
(defn step [{:keys [actors phase wins losses] :as s} id [op arg] now]
  (let [[x y hp] (actors id) human (= id "you") live (= phase "live")
        p (when (= op :move) (mapv + [x y] arg))]
    (cond
      (= op :chat) [s [(str "chat " id " " arg)]]
      (= op :help)
      [s [(str "chat " id " Команды: начать раунд; иди вверх/вниз/влево/вправо; "
               "стреляй в X Y; покажи карту; покажи состояние; "
               "поставь на паузу; продолжить игру. Управление: WASD, ЛКМ — огонь, "
               "P — пауза, TAB — статистика, пробел — новый раунд.")]]
      (and human (= op :start) (#{"ready" "won" "lost"} phase))
      [(merge (if (= 3 (max wins losses)) initial s)
              {:actors spawn :phase "live" :timers {}}) []]
      (and human live (= op :pause)) [(assoc s :phase "paused") []]
      (and human (= phase "paused") (= op :resume)) [(assoc s :phase "live") []]
      (or (not live) (zero? hp) (< now (get-in s [:timers id op] 0))) [s []]
      (and p (floor? p) (not (occupant actors p)))
      [(-> s (assoc-in [:actors id] (conj p hp))
           (assoc-in [:timers id :move] (+ now (if human 100 300)))) []]
      (and (= op :fire) (floor? arg) (not= arg [x y])) (shoot s id [x y] arg now)
      :else [s []])))
