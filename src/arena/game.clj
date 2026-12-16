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
        hurt? (= victim "you")
        next-state (assoc-in s [:timers id :fire] (+ now 940))]
    [(if hurt?
       (finish (update-in next-state [:actors victim 2] #(max 0 (- % 12))))
       next-state)
     [(str/join " " ["beam" id (first pos) (second pos) u v (if hurt? victim "-")])]]))

(def guns {1 {:name "VOLT" :size 30 :delay 105 :damage 17}
           2 {:name "EMBER" :size 18 :delay 165 :damage 26}})
(def loadout {:slot 1 :ammo {1 30 2 18} :reload 0})
(defn position [s] (or (:pos s) (subvec (get-in s [:actors "you"]) 0 2)))
(defn cell [p] (mapv #(Math/round (double %)) p))
(defn angle [n] (Math/toRadians (/ n 100.0)))
(defn pose [s] (str/join " " (cons "pose" (position s))))
(defn equipment [{:keys [slot ammo reload]}]
  (str/join " " ["gear" slot (ammo slot) reload]))

;; The continuous camera shares the nearest tile with the Prolog world.
(defn clear-at? [actors [x y]]
  (and (not (occupant (dissoc actors "you") (cell [x y])))
       (every? floor? (for [dx [-0.19 0.19] dy [-0.19 0.19]]
                        (cell [(+ x dx) (+ y dy)])))))

(defn walk [s degrees now]
  (let [[x y] (position s) a (angle degrees)
        dt (min 65 (max 0 (- now (get s :walk-time (- now 33)))))
        stride (* 0.0038 dt)
        choose (fn [old p] (if (clear-at? (:actors s) p) p old))
        [u _] (choose [x y] [(+ x (* stride (Math/cos a))) y])
        p (choose [u y] [u (+ y (* stride (Math/sin a)))])
        ns (-> s (assoc :pos p :walk-time now)
                (assoc-in [:actors "you"] (conj (cell p) (get-in s [:actors "you" 2]))))]
    [ns [(pose ns)]]))

;; Follow the crosshair in world space. A wall stops the ray before any
;; character behind it. The maximum distance covers the whole arena.
(defn sight [s [yaw pitch]]
  (let [[x y] (position s) a (angle yaw) dx (Math/cos a) dy (Math/sin a)
        dz (Math/tan (angle pitch)) actors (dissoc (:actors s) "you")]
    (loop [d 0.0]
      (let [u (+ x (* dx d)) v (+ y (* dy d)) h (+ 0.645 (* dz d))
            [i j :as tile] (cell [u v]) id (occupant actors tile)]
        (cond (or (not (floor? tile)) (< h 0) (> h 1.0) (> d 30)) [tile nil]
              (and id (< (abs (- u i)) 0.26) (< (abs (- v j)) 0.26)) [tile id]
              :else (recur (+ d 0.025)))))))

(defn burst [s aim now]
  (let [{:keys [slot ammo] :as gear} (:gear s)
        {:keys [delay damage]} (guns slot)
        [[u v] victim] (sight s aim)
        [x y] (cell (position s))
        next-gear (update-in gear [:ammo slot] dec)
        result (-> s (assoc :gear next-gear) (assoc-in [:timers "you" :fire] (+ now delay))
                   (cond-> victim (update-in [:actors victim 2] #(max 0 (- % damage))))
                   finish)]
    [result [(equipment next-gear) (str/join " " ["beam" "you" x y u v (or victim "-")])]]))

(defn parse-command [line]
  (let [s (-> line str/trim str/lower-case (str/replace #"[.!?]+$" ""))]
    (or ({"начать раунд" [:start] "покажи карту" [:map] "покажи состояние" [:look]
          "поставь на паузу" [:pause] "продолжить игру" [:resume]
          "помощь" [:help] "help" [:help]
          "проверить готовность" [:sync] "перезарядить" [:reload] "взять первый" [:switch 1] "взять второй" [:switch 2]} s)
        (when-let [[_ n] (re-matches #"идти под углом (-?\d{1,5})" s)]
          [:walk (parse-long n)])
        (when-let [[_ a b] (re-matches #"огонь по прицелу (-?\d{1,5}) (-?\d{1,4})" s)]
          [:burst [(parse-long a) (max -7000 (min 7000 (parse-long b)))]])
        (when-let [[_ d] (re-matches #"(?:иди|шагни) (вверх|вниз|влево|вправо)" s)]
          [:move (directions d)])
        (when-let [[_ x y] (re-matches #"стреляй в (\d{1,2}) (\d{1,2})" s)]
          [:fire [(parse-long x) (parse-long y)]])
        (when-let [[_ msg] (re-matches #"скажи (.{1,80})" s)] [:chat msg]))))

;; Pure transition. Events are delivered only after STM commits.
(defn transition [{:keys [actors phase wins losses] :as s} id [op arg] now]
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
      (let [fresh (assoc initial :phase "live" :gear loadout)
            round (if (= 3 (max wins losses)) fresh (assoc fresh :wins wins :losses losses))]
        [round [(pose round) (equipment loadout)]])
      (and human live (= op :pause)) [(assoc s :phase "paused") []]
      (and human (= phase "paused") (= op :resume)) [(assoc s :phase "live") []]
      (or (not live) (zero? hp) (< now (get-in s [:timers id op] 0))) [s []]
      (and human (= op :fire) (floor? arg) (not= arg [x y]))
      (let [[u v] (position s) [tx ty] arg
            a (Math/toDegrees (Math/atan2 (- ty v) (- tx u)))]
        (transition s id [:burst [(* 100 a) 0]] now))
      (and human (= op :walk)) (walk s arg now)
      (and human (= op :switch) (zero? (get-in s [:gear :reload])))
      (let [gear (assoc (:gear s) :slot arg)] [(assoc s :gear gear) [(equipment gear)]])
      (and human (#{:reload :burst} op))
      (let [{:keys [slot ammo reload] :as gear} (:gear s)]
        (cond
          (pos? reload) [s []]
          (or (= op :reload) (zero? (ammo slot)))
          (if (= (ammo slot) (:size (guns slot))) [s []]
              (let [g (assoc gear :reload (+ now 1200))] [(assoc s :gear g) [(equipment g)]]))
          (< now (get-in s [:timers id :fire] 0)) [s []]
          :else (burst s arg now)))
      (and p (floor? p) (not (occupant actors p)))
      [(-> s (assoc-in [:actors id] (conj p hp))
           (cond-> human (assoc :pos p))
           (assoc-in [:timers id :move] (+ now (if human 100 300))))
       (if human [(str "pose " (first p) " " (second p))] [])]
      (and (not human) (= op :fire) (floor? arg) (not= arg [x y])) (shoot s id [x y] arg now)
      :else [s []])))

(defn step [s id cmd now]
  (let [{:keys [slot reload] :as gear} (:gear s)]
    (if (and reload (pos? reload) (>= now reload))
      (let [ready (-> gear (assoc :reload 0) (assoc-in [:ammo slot] (:size (guns slot))))
            [next-state events] (transition (assoc s :gear ready) id cmd now)]
        [next-state (into [(equipment ready)] events)])
      (transition s id cmd now))))
