(ns arena.view
  (:require [clojure.string :as str])
  (:import [java.awt Color Font BasicStroke RenderingHints Graphics2D]))

(def mint "57F5C2")
(def red "FF7065")
(def white "F4F4ED")
(def muted "A0B1BB")
(def ink "0C131B")
(defn color [hex] (Color. (Integer/parseInt hex 16)))
(defn box [^Graphics2D g c x y w h]
  (.setColor g (color c)) (.fillRect g x y w h))
(defn circle [^Graphics2D g c x y r]
  (.setColor g (color c)) (.fillOval g (- x r) (- y r) (* 2 r) (* 2 r)))
(defn label [^Graphics2D g c size x y s]
  (.setColor g (color c)) (.setFont g (Font. "SansSerif" Font/BOLD size))
  (.drawString g (str s) (int x) (int y)))
(defn center [g c size y s]
  (let [font (Font. "SansSerif" Font/BOLD size)]
    (label g c size (- 460 (quot (.stringWidth (.getFontMetrics g font) s) 2)) y s)))

(defn terrain [g rows]
  (doseq [[j row] (map-indexed vector rows) [i tile] (map-indexed vector row)
          :let [x (* i 40) y (+ 76 (* j 40))]]
    (cond
      (= tile \.) (box g (if (even? (+ i j)) "202E39" "212F3A") x y 39 39)
      (or (#{0 22} i) (#{0 14} j))
      (do (box g "18212B" x y 39 39)
          (box g "344552" (+ x 16) (+ y 18) 8 3))
      :else
      (do (box g "101921" x y 40 40)
          (box g "405461" (+ x 1) y 38 35)
          (box g "637985" (+ x 1) y 38 3)
          (box g "334652" (+ x 5) (+ y 6) 30 25)
          (doseq [n [9 15 21]] (box g "465B67" (+ x 9) (+ y n) 22 3))
          (box g "F3BC69" (+ x 29) (+ y 30) 6 3))))
  (doseq [[x y name] [[64 190 "A"] [732 534 "B"]]]
    (label g "3B515E" 46 x y name)))

(defn px [x] (+ 20 (* 40 x)))
(defn py [y] (+ 96 (* 40 y)))
(defn avatar [g [id x y hp] aim]
  (let [hero (= id "you") c (if hero mint red) u (px x) v (py y)
        [a b] aim angle (Math/atan2 (- b v) (- a u))]
    (when (pos? hp)
      (circle g ink u (+ v 3) 17)
      (circle g c u v 15)
      (circle g ink u v 11)
      (circle g c u v 8)
      (box g ink (- u 6) (- v 3) 12 5)
      (circle g white (+ u (int (* 13 (Math/cos angle)))) (+ v (int (* 13 (Math/sin angle)))) 4)
      (box g ink (- u 16) (- v 23) 32 5)
      (box g c (- u 15) (- v 22) (quot (* 30 hp) (if hero 100 50)) 3)
      (when-not hero (label g white 10 (- u 10) (+ v 28) (str/upper-case id))))))

(defn stats-panel [^Graphics2D g {:keys [shots hits kills damage-dealt damage-taken]}]
  (let [accuracy (if (pos? shots) (int (Math/round (* 100.0 (/ hits shots)))) 0)
        rows [["ВЫСТРЕЛЫ" shots]
              ["ПОПАДАНИЯ" hits]
              ["ТОЧНОСТЬ" (str accuracy "%")]
              ["УНИЧТОЖЕНО БОТОВ" kills]
              ["НАНЕСЕНО УРОНА" damage-dealt]
              ["ПОЛУЧЕНО УРОНА" damage-taken]]]
    (.setColor g (Color. 6 13 21 238)) (.fillRoundRect g 265 174 390 390 14 14)
    (box g mint 265 174 390 4)
    (center g mint 21 216 "СТАТИСТИКА МАТЧА")
    (doseq [[i [caption value]] (map-indexed vector rows)
            :let [y (+ 258 (* i 43))]]
      (label g muted 13 300 y caption)
      (label g white 18 570 y value))
    (center g muted 11 535 "TAB  /  ЗАКРЫТЬ")))

(defn draw [^Graphics2D g {:keys [rows phase wins losses players online aim beams log stats stats-visible]} now]
  (.setRenderingHint g RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
  (box g ink 0 0 920 752)
  (terrain g rows)
  (let [[_ x y hp] (first players) bots (count (filter #(pos? (last %)) (rest players)))
        match (= 3 (max wins losses))]
    (label g mint 23 25 35 "SECTOR  07")
    (label g muted 11 26 55 "АРЕНА   /   ДО 3 ПОБЕД")
    (label g mint 14 330 43 "ВЫ")
    (center g white 30 49 (str wins "   :   " losses))
    (label g red 14 538 43 "БОТЫ")
    (label g muted 12 739 29 "В СТРОЮ")
    (doseq [i (range 3)] (box g (if (< i bots) red "344552") (+ 740 (* i 45)) 40 38 10))
    (doseq [p players] (avatar g p (if (= "you" (first p)) aim [(px x) (py y)])))
    (doseq [[t id a b u v hit] beams :when (< (- now t) 125)]
      (.setStroke g (BasicStroke. 3.0))
      (.setColor g (color (if (= id "you") mint red)))
      (.drawLine g (px a) (py b) (px u) (py v))
      (circle g white (px u) (py v) (if (= hit "-") 3 9)))
    (label g mint 18 24 708 (str "HP   " (or hp 0)))
    (doseq [i (range 10)] (box g (if (< (* 10 i) (or hp 0)) mint "344552") (+ 25 (* 18 i)) 720 15 6))
    (label g white 13 238 706 "WASD   движение      ЛКМ   огонь      P   пауза      Enter   команда")
    (label g muted 13 238 730 (apply str (take 75 (str/join "    " log))))
    (when (or (not= phase "live") (< online 4))
      (.setColor g (Color. 6 13 21 148)) (.fillRect g 0 76 920 600)
      (box g ink 188 284 544 182)
      (box g mint 188 284 544 4)
      (center g muted 13 321 (str "ОДИНОЧНАЯ ИГРА     /     PROLOG    " (max 0 (dec online)) " ИЗ 3"))
      (center g white 32 369
              (cond (< online 4) "Ждём ботов"
                    (= phase "won") (if match "Матч выигран" "Раунд выигран")
                    (= phase "lost") (if match "Матч проигран" "Раунд проигран")
                    (= phase "paused") "Пауза"
                    :else "Вы против трёх ботов"))
      (center g mint 16 418
              (cond (< online 4) "Проверьте запуск SWI-Prolog в терминале"
                    (= phase "paused") "P    /    Продолжить"
                    match "ПРОБЕЛ    /    Новый матч"
                    :else "ПРОБЕЛ    /    Начать раунд")))
    (when stats-visible (stats-panel g (or stats {})))))
