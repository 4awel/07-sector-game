  (ns arena.view
  (:require [arena.game :as game] [clojure.string :as str])
  (:import [arena Renderer] [java.awt Color Font BasicStroke RenderingHints Graphics2D GradientPaint]))

(def mint "62F8D0")
(def red "FF775E")
(def white "FFF6E5")
(def muted "A6B7C7")
(def ink "0C131B")
(defn color [hex] (Color. (Integer/parseInt hex 16)))
(defn box [^Graphics2D g c x y w h]
  (.setColor g (if (string? c) (color c) c)) (.fillRect g x y w h))
(defn label [^Graphics2D g c size x y s]
  (.setColor g (color c)) (.setFont g (Font. "SansSerif" Font/BOLD size))
  (.drawString g (str s) (int x) (int y)))
(defn center [g c size y s]
  (let [font (Font. "SansSerif" Font/BOLD size)]
    (label g c size (- 480 (quot (.stringWidth (.getFontMetrics g font) s) 2)) y s)))
(def glass (Color. 7 12 27 211))
(def engine (delay (Renderer.)))
(defn radar [^Graphics2D g rows players [x y] yaw]
  (box g glass 20 20 150 102)
  (doseq [[j row] (map-indexed vector rows) [i tile] (map-indexed vector row)
          :when (= tile \#)]
    (box g "536078" (+ 26 (* 6 i)) (+ 26 (* 6 j)) 6 6))
  (doseq [[_ a b hp] (rest players) :when (pos? hp)]
    (box g red (+ 26 (* 6 a)) (+ 26 (* 6 b)) 6 6))
  (let [p (.create g)]
    (.translate p (double (+ 29 (* 6 x))) (double (+ 29 (* 6 y))))
    (.rotate p (double yaw)) (.setColor p (color mint))
    (.fillPolygon p (int-array [8 -5 -2 -5]) (int-array [0 -5 0 5]) 4)
    (.dispose p)))

(defn scene [g {:keys [rows players yaw pitch pos beams gear moving]} now]
  (let [[_ x y] (first players) [a b] (or pos [x y])
        shot (fn [id] (some #(when (= id (second %)) (- now (first %))) (reverse beams)))
        age (or (shot "you") 9999)
        bots (for [[id u v hp] (rest players) :when (pos? hp)]
               [u v ({"fox" 0xff483a "ivy" 0xff285e "max" 0xff872d} id)
                (* 0.035 (Math/sin (+ u (/ now 105.0)))) (if (< (or (shot id) 9999) 90) 1 0)])
        reload (- (:reload gear 0) now)
        image (.render ^Renderer @engine (into-array String rows)
                       a b yaw pitch (double-array (mapcat identity bots)) (:slot gear 1)
                       (* 0.042 (max 0.0 (- 1.0 (/ age 115.0))))
                       (if moving (* 0.008 (Math/sin (/ now 85.0))) 0.0)
                       (if (pos? reload) (* 0.30 (Math/sin (* Math/PI (/ reload 1200.0)))) 0.0)
                       (< age 53))]
    (.drawImage ^Graphics2D g image 0 0 nil)))

(defn round-label [phase wins losses]
  ;; Сервер уже увеличил счёт, если раунд закончился.
  (let [finished? (#{"won" "lost"} phase)]
    (format "РАУНД  %02d" (+ wins losses (if finished? 0 1)))))

(defn hp-color [hp]
  (cond (< hp 25) "FF5058"
        (< hp 50) "FFD34E"
        :else "55ED91"))

(defn critical-frame [^Graphics2D g now]
  (let [alpha (int (+ 112 (* 28 (Math/sin (/ now 285.0)))))
        edge (Color. 244 18 42 alpha)
        clear (Color. 244 18 42 0)]
    (doseq [[x y dx dy w h] [[0 0 60 0 60 540] [960 0 -60 0 60 540]
                             [0 0 0 60 960 60] [0 540 0 -60 960 60]]]
      (.setPaint g (GradientPaint. (float x) (float y) edge
                                   (float (+ x dx)) (float (+ y dy)) clear))
      (.fillRect g (min x (+ x dx)) (min y (+ y dy)) w h))
    (doseq [[x y w h] [[0 0 960 4] [0 536 960 4] [0 0 4 540] [956 0 4 540]]]
      (box g "FF3245" x y w h))))
(defn hud [^Graphics2D g {:keys [rows players pos yaw wins losses beams gear locked mute]} now]
  (let [[_ x y hp] (first players) slot (:slot gear 1) gun (game/guns slot)
        health-color (hp-color hp)
        c (if (= slot 1) mint "FFAC5B")
        hit (some (fn [[t id _ _ _ _ victim]]
                    (and (= id "you") (not= "-" victim) (< (- now t) 140))) beams)
        hurt (some #(and (= "you" (last %)) (< (- now (first %)) 240)) beams)]
    (when hurt
      (.setColor g (Color. 255 40 14 48)) (.fillRect g 0 0 960 540)
      (.setStroke g (BasicStroke. 14.0)) (.drawRect g 0 0 960 540))
    (when (< hp 25) (critical-frame g now))
    (radar g rows players (or pos [x y]) yaw)
    (when (or locked mute)
      (box g glass 20 123 150 20)
      (label g mint 10 26 137 (str (when locked "M  ЗАХВАТ  ") (when mute "V  БЕЗ ЗВУКА"))))
    (box g glass 373 18 214 48)
    (box g mint 373 18 4 48) (box g red 583 18 4 48)
    (label g mint 24 397 50 wins)
    (center g white 14 47 (round-label "live" wins losses))
    (label g red 24 546 50 losses)
    (doseq [[i [id _ _ health]] (map-indexed vector (rest players))]
      (let [a (+ 732 (* 69 i))]
        (box g glass a 20 62 32)
        (label g (if (pos? health) white muted) 12 (+ a 15) 40 (str/upper-case id))
        (box g red a 49 (* 62 (/ health 50.0)) 3)))
    (doseq [[x y w h] [[466 269 9 2] [485 269 9 2] [479 256 2 9] [479 275 2 9] [479 269 2 2]]]
      (box g ink (dec x) (dec y) (+ w 2) (+ h 2)) (box g white x y w h))
    (when hit
      (.setColor g (color red)) (.setStroke g (BasicStroke. 3.0))
      (doseq [i [-1 1] j [-1 1]]
        (.drawLine g (+ 480 (* 5 i)) (+ 270 (* 5 j)) (+ 480 (* 12 i)) (+ 270 (* 12 j)))))
    (box g glass 20 455 177 65)
    (box g health-color 34 478 20 6) (box g health-color 41 471 6 20)
    (label g health-color 26 65 490 hp)
    (label g muted 12 134 487 "HP")
    (box g "475164" 34 501 148 5)
    (box g health-color 34 501 (Math/round (* 1.48 hp)) 5)
    (box g glass 747 455 193 65)
    (label g c 14 761 481 (:name gun))
    (label g muted 11 761 503 "АВТО")
    (label g white 31 846 499 (:ammo gear 30))
    (label g muted 13 894 498 (str "/ " (:size gun)))
    (when (> (:reload gear 0) now)
      (box g glass 391 347 178 31)
      (center g white 12 367 "ПЕРЕЗАРЯДКА")
      (box g c 391 375 (* 178 (- 1 (/ (- (:reload gear) now) 1200.0))) 3))))

(defn result-screen [^Graphics2D g phase online wins losses]
  (let [won? (= phase "won")
        match? (= 3 (max wins losses))
        accent (if won? mint red)
        tint (if won? (Color. 5 87 76 185) (Color. 129 30 43 185))
        title (if match? (if won? "ПОБЕДА" "ПОРАЖЕНИЕ")
                         (if won? "РАУНД ВЫИГРАН" "РАУНД ПРОИГРАН"))]
    (box g (Color. 5 10 23 166) 0 0 960 540)
    (.setPaint g (GradientPaint. 0.0 86.0 tint 0.0 365.0 (Color. 6 12 27 230)))
    (.fillRect g 0 86 960 279)
    ;; Двойная нашивка направлена вверх при победе и вниз при поражении.
    (doseq [y [82 96]]
      (let [dy (if won? -13 13)]
        (.setColor g (color accent))
        (.fillPolygon g (int-array [449 480 511 511 480 449])
                      (int-array [y (+ y dy) y (+ y 😍 (+ y dy 😍 (+ y 8)]) 6)))
    (center g accent 14 148 (str (round-label phase wins losses)
                                 (when match? "    /    ИТОГ МАТЧА")))
    (center g white (if match? 62 48) 216 title)
    (box g accent 430 238 100 3)
    (center g white 42 310 (str wins "   :   " losses))
    (label g mint 16 302 302 "ВЫ")
    (label g red 16 596 302 "БОТЫ")
    (doseq [i (range 3)]
      (box g (if (< i wins) mint "465061") (+ 270 (* i 33)) 320 28 5)
      (box g (if (< i losses) red "465061") (+ 596 (* i 33)) 320 28 5))
    (box g accent 300 387 360 46)
    (center g ink 15 416
            (cond (< online 4) "ЖДЁМ ПОДКЛЮЧЕНИЯ БОТОВ"
                  match? "ПРОБЕЛ    /    НОВЫЙ МАТЧ"
                  :else "ПРОБЕЛ    /    СЛЕДУЮЩИЙ РАУНД"))
    (center g white 12 458 "TAB    /    СТАТИСТИКА МАТЧА")))
(defn menu [^Graphics2D g phase online wins losses]
  (.setPaint g (GradientPaint. 0.0 0.0 (Color. 6 10 26 252) 735.0 0.0 (Color. 6 10 26 0)))
  (.fillRect g 0 0 960 540)
  (let [title (if (= phase "paused") "ПАУЗА" "SECTOR")]
    (box g mint 48 109 34 4)
    (label g mint 13 94 116 "ГРУЗОВОЙ ПОРТ    /    1 × 3")
    (label g white 74 43 198 title)
    (if (= title "SECTOR")
      (label g mint 74 365 198 "07")
      (label g white 18 49 233 (str (round-label phase wins losses) "    •    " wins " : " losses)))
    (box g mint 49 261 337 49)
    (label g ink 15 67 292
           (cond (< online 4) (str "ПОДКЛЮЧЕНИЕ БОТОВ    " (max 0 (dec online)) " / 3")
                 (= phase "paused") "P    /    ПРОДОЛЖИТЬ"
                 :else "ПРОБЕЛ    /    НАЧАТЬ РАУНД"))
    (doseq [[i s] (map-indexed vector ["WASD   движение     •     Мышь   обзор"
                                      "ЛКМ   огонь     •     R   перезарядка"
                                      "1   VOLT     /     2   EMBER"
                                      "P   пауза     •     Enter   чат"
                                      "M   захват мыши     •     V   звук"])]
      (label g white 14 50 (+ 355 (* 26 i)) s))))

(defn stats-panel [^Graphics2D g {:keys [shots hits kills damage-dealt damage-taken]}]
  (let [accuracy (if (pos? shots) (int (Math/round (* 100.0 (/ hits shots)))) 0)
        rows [["ВЫСТРЕЛЫ" shots]
              ["ПОПАДАНИЯ" hits]
              ["ТОЧНОСТЬ" (str accuracy "%")]
              ["УНИЧТОЖЕНО БОТОВ" kills]
              ["НАНЕСЕНО УРОНА" damage-dealt]
              ["ПОЛУЧЕНО УРОНА" damage-taken]]]
    (.setColor g (Color. 6 13 21 238)) (.fillRoundRect g 285 75 390 390 14 14)
    (box g mint 285 75 390 4)
    (center g mint 21 117 "СТАТИСТИКА МАТЧА")
    (doseq [[i [caption value]] (map-indexed vector rows)
            :let [y (+ 159 (* i 43))]]
      (label g muted 13 300 y caption)
      (label g white 18 570 y value))
    (center g muted 11 436 "TAB  /  ЗАКРЫТЬ")))

(defn draw [^Graphics2D g state now]
  (let [{:keys [rows players phase online wins losses log] :as s}
        (merge {:yaw 0.0 :pitch -0.035 :wins 0 :losses 0 :online 0} state)]
    (.setRenderingHint g RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
    (box g ink 0 0 960 540)
    (when (and (seq rows) (seq players)) (scene g s now))
    (cond
      (and (= phase "live") (= online 4)) (hud g s now)
      (#{"won" "lost"} phase) (result-screen g phase online wins losses)
      :else (menu g phase online wins losses))
    (when (and (:stats-visible s) (:stats s)) (stats-panel g (:stats s)))
    (when (seq log)
      (box g glass 203 477 535 43)
      (doseq [[i msg] (map-indexed vector (take-last 3 log))]
        (label g white 11 211 (+ 489 (* 13 i)) (apply str (take 72 msg)))))))
