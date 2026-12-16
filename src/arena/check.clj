(ns arena.check
  (:require [arena.main :as app] [arena.game :as g] [arena.server :as net]
            [arena.view :as view] [clojure.test :refer :all])
  (:import [java.net Socket] [java.awt.image BufferedImage]))

(def live (assoc g/initial :phase "live" :gear g/loadout))
(defn play [s cmd t] (first (g/step s "you" (g/parse-command cmd) t)))
(deftest rules
  (is (= live (play g/initial "Начать раунд!" 1)))
  (is (= ["chat you Команды: начать раунд; иди вверх/вниз/влево/вправо; стреляй в X Y; покажи карту; покажи состояние; поставь на паузу; продолжить игру. Управление: WASD, ЛКМ — огонь, P — пауза, TAB — статистика, пробел — новый раунд."]
         (second (g/step g/initial "you" (g/parse-command "помощь") 1))))
  (is (= live (play live "стреляй в 99 99" 1)))
  (is (= live (play live "иди в никуда" 1)))
  (let [left (play live "иди влево" 1)]
    (is (= [1 7 100] (get-in left [:actors "you"])))
    (is (= left (play left "иди вправо" 20)))
    (is (= left (play left "иди влево" 300))))
  (let [paused (play live "поставь на паузу" 10)]
    (is (= paused (play paused "иди вверх" 300)))
    (is (= live (play paused "продолжить игру" 400))))
  (is (= 50 (get-in (play live "стреляй в 20 7" 10) [:actors "ivy" 2])))
  (let [s (assoc live :wins 2 :actors {"you" [2 7 100] "ivy" [4 7 50] "max" [5 7 0] "fox" [6 7 0]})
        shot (play s "стреляй в 4 7" 10)
        won (-> shot (play "стреляй в 4 7" 250) (play "стреляй в 4 7" 450))]
    (is (= 33 (get-in shot [:actors "ivy" 2])))
    (is (= shot (play shot "стреляй в 4 7" 15)))
    (is (= ["won" 3] ((juxt :phase :wins) won)))
    (is (= live (play won "начать раунд" 300)))))

(deftest first-person
  (let [target (assoc-in live [:actors "ivy"] [5 7 50])
        fire "огонь по прицелу 0 -200"
        shot (play target fire 100)
        reloading (play shot "перезарядить" 200)
        second-gun (play target "взять второй" 1)]
    (is (= 33 (get-in shot [:actors "ivy" 2])))
    (is (= 29 (get-in shot [:gear :ammo 1])))
    (is (= shot (play shot fire 160)))
    (is (= 50 (get-in (play target "огонь по прицелу 0 4500" 100) [:actors "ivy" 2])))
    (is (= 50 (get-in (play live fire 100) [:actors "ivy" 2])))
    (is (= reloading (play reloading fire 600)))
    (is (= 30 (get-in (play reloading "проверить готовность" 1400) [:gear :ammo 1])))
    (is (= 24 (get-in (play second-gun fire 200) [:actors "ivy" 2])))
    (is (= 17 (get-in (play second-gun fire 200) [:gear :ammo 2])))
    (is (= 0 (get-in (play (assoc-in target [:gear :ammo 1] 1) fire 200) [:gear :ammo 1]))))
  (let [states (reductions #(play %1 "идти под углом 0" %2) live (range 0 4000 35))
        end (last states)]
    (is (< 14.0 (first (:pos end)) 14.32))
    (is (= [14 7 100] (get-in end [:actors "you"])))
    (is (every? #(= (g/cell (g/position %)) (subvec (get-in % [:actors "you"]) 0 2)) states)))
  (is (= ["идти под углом 9000" "огонь по прицелу 9000 0"]
         (last (app/input {:yaw (/ Math/PI 2) :pitch 0 :keys [87] :held true} 100)))))

(deftest render-scenes
  (let [im (BufferedImage. 960 540 BufferedImage/TYPE_INT_RGB)
        canvas (.createGraphics im)
        base (app/receive {:rows g/board :online 4} (g/snapshot live) 1000)
        frame (fn [s]
                (view/draw canvas s 1000)
                (hash (vec (.getRGB im 470 240 340 220 nil 0 340))))]
    (try
      (is (not= (frame base) (frame (assoc base :gear {:slot 2 :ammo 18}))))
      (is (not= (frame base) (frame (assoc base :yaw 1.57))))
      (is (not= (frame base) (frame (app/receive base "beam you 2 7 6 7 -" 980))))
      (is (not= (frame base) (frame (app/receive base "gear 1 4 1600" 999))))
      (finally (.dispose canvas)))))

(deftest match-statistics
  (let [players [["you" 2 7 100] ["fox" 20 2 50] ["ivy" 20 7 25] ["max" 20 12 0]]
        base {:wins 0 :losses 0 :players players :gear {:slot 2} :stats app/empty-stats}
        shot (app/receive base "beam you 2 7 20 7 ivy" 10)
        stats (:stats shot)
        next-state (app/receive shot "state live 0 0 you 2 7 100 fox 20 2 50 ivy 20 7 0 max 20 12 0" 11)
        incoming (app/receive next-state "beam fox 20 2 2 7 you" 12)]
    (is (= {:shots 1 :hits 1 :kills 1 :damage-dealt 25 :damage-taken 0} stats))
    (is (= 12 (get-in incoming [:stats :damage-taken])))
    (is (= 0 (get-in (app/receive (assoc base :wins 3)
                                  "state live 0 0 you 2 7 100 fox 20 2 50 ivy 20 7 50 max 20 12 50" 13)
                      [:stats :shots])))))

(defn until [in pred]
  (let [limit (+ 18000 (System/currentTimeMillis))]
    (loop [s {:aim [500 400] :online 0 :log []}]
      (when (> (System/currentTimeMillis) limit) (throw (ex-info "timeout" s)))
      (let [line (.readLine in)
            next-s (app/receive s line (System/currentTimeMillis))]
        (if (pred next-s) next-s (recur next-s))))))

(deftest real-match
  (let [{:keys [listener port world]} (net/start 0)
        ps (app/bots port)]
    (try
      (with-open [socket (Socket. "127.0.0.1" port)]
        (.setSoTimeout socket 6000)
        (let [out (net/writer socket) in (net/reader socket)]
          (.println out "я you")
          (let [ready (until in #(= 4 (:online %)))
                image (BufferedImage. 960 540 BufferedImage/TYPE_INT_RGB)]
            (is (= g/board (:rows ready)))
            (view/draw (.createGraphics image) ready 0)
            (is (not= (.getRGB image 0 0) (.getRGB image 100 376))))
          (.println out "скажи кто здесь")
          (is (= 3 (count (set (:log (until in #(and (= 3 (count (:log %)))
                                                      (every? (fn [s] (.contains s "на связи")) (:log %)))))))))
          (.println out "начать раунд")
          (.println out "взять второй")
          (.println out "огонь по прицелу 0 0")
          (is (= 17 (get-in (until in #(= 17 (get-in % [:gear :ammo]))) [:gear :ammo])))
          (let [end (until in #(= "lost" (:phase %)))]
            (is (= 1 (:losses end)))
            (is (every? #(not= (g/spawn %) (get-in @world [:actors %])) (rest g/ids))))
          (.println out "начать раунд")
          (is (= 100 (last (first (:players (until in #(= "live" (:phase %))))))))))
      (finally (doseq [p ps] (.destroy p)) (.close listener)))))

(defn -main [& _]
  (let [{:keys [error fail]} (run-tests 'arena.check)]
    (shutdown-agents)
    (System/exit (if (zero? (+ error fail)) 0 1))))
