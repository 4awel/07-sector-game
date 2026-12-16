(ns arena.main
  (:require [arena.game :as game] [arena.sound :as sound] [arena.server :as net] [arena.view :as view] [clojure.string :as str])
  (:import [javax.swing JFrame JPanel SwingUtilities Timer JTextField BorderFactory]
           [java.awt Dimension BorderLayout Cursor Font]
           [java.awt.event KeyAdapter MouseAdapter FocusAdapter ActionListener]
           [java.net Socket]))

(defn bots [port]
  (mapv (fn [id]
          (let [p (.start (.inheritIO (ProcessBuilder.
                                      ^java.util.List ["swipl" "-q" "-s" "bot.pl" "--" id (str port)])))]
            (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(.destroy p)))
            p))
        ["fox" "ivy" "max"]))

(defn note [s msg] (update s :log #(vec (take-last 3 (conj % msg)))))
(def empty-stats
  {:shots 0
   :hits 0
   :kills 0
   :damage-dealt 0
   :damage-taken 0})
(defn receive [s line now]
  (let [[kind a b c & more] (str/split line #" ")]
    (case kind
      "pose" (assoc s :pos [(parse-double a) (parse-double b)])
      "gear" (assoc s :gear {:slot (parse-long a) :ammo (parse-long b) :reload (parse-long c)})
      "map" (assoc s :rows (str/split a #"/"))
      "online" (assoc s :online (parse-long a))
      "state" (let [wins (parse-long b)
                    losses (parse-long c)
                    players (mapv (fn [[id x y h]] [id (parse-long x) (parse-long y) (parse-long h)])
                                  (partition 4 more))
                    new-match? (and (= "live" a)
                                    (= 3 (max (or (:wins s) 0) (or (:losses s) 0)))
                                    (zero? wins) (zero? losses))]
                (assoc (if (and (= a "live") (#{"ready" "lost" "won"} (:phase s)))
                         (assoc s :yaw 0.0 :pitch -0.035 :beams [] :held false) s)
                       :phase a :wins wins :losses losses :players players
                       :stats (if new-match? empty-stats (or (:stats s) empty-stats))))
      "beam" (let [[u v hit] more
                   players (:players s)
                   target-hp (some (fn [[id _ _ hp]] (when (= id hit) hp)) players)
                   shooter-hp (some (fn [[id _ _ hp]] (when (= id "you") hp)) players)
                   player-shot? (= a "you")
                   successful-hit? (and player-shot? (not= hit "-"))
                   damage (if player-shot? (:damage (game/guns (get-in s [:gear :slot] 1))) 12)
                   stats (or (:stats s) empty-stats)
                   stats (cond
                           player-shot?
                           (-> stats
                               (update :shots inc)
                               (cond-> successful-hit?
                                 (update :hits inc)
                                 successful-hit?
                                 (update :damage-dealt + (min damage (or target-hp 0)))
                                 (and successful-hit?
                                      (<= (or target-hp 0) damage)
                                      (pos? (or target-hp 0)))
                                 (update :kills inc)))

                           (= hit "you")
                           (update stats :damage-taken + (min damage (or shooter-hp 0)))

                           :else stats)]
               (-> s
                   (assoc :stats stats)
                   (update :beams #(conj (vec (take-last 6 %))
                                         [now a (parse-long b) (parse-long c) (parse-long u) (parse-long v) hit]))))
      "chat" (let [msg (str a " · " (str/join " " (drop 2 (str/split line #" "))))]
               (reduce note s (re-seq #".{1,72}(?: +|$)|.{72}" msg)))
      "error" (note s (subs line 6))
      s)))

(defn hundredths [rad] (Math/round (* 100.0 (Math/toDegrees (Math/IEEEremainder rad (* 2 Math/PI))))))
(defn input [{:keys [yaw pitch keys held gear]} now]
  (let [down (fn [k] (if (some #{k} keys) 1 0))
        f (- (down 87) (down 83)) r (- (down 68) (down 65))
        moving (not= 0 f r)
        turn (* 0.042 (- (down 39) (down 37)))
        yaw (+ yaw turn)
        reload (:reload gear 0)]
    [yaw moving
     (cond-> []
       moving (conj (str "идти под углом " (hundredths (+ yaw (Math/atan2 r f)))))
       (and (pos? reload) (>= now reload)) (conj "проверить готовность")
       (or held (pos? (down 17))) (conj (str "огонь по прицелу " (hundredths yaw) " " (hundredths pitch))))]))

(defn action [f] (reify ActionListener (actionPerformed [_ _] (f))))
(defn controls [socket scale]
  (let [in (net/reader socket) out (net/writer socket)
        send! #(.println out (str %))
        bank (future (when-not (java.awt.GraphicsEnvironment/isHeadless) (sound/open-bank)))
        pointer (delay (try (java.awt.Robot.) (catch Exception _ nil)))
        state (volatile! {:online 0 :wins 0 :losses 0 :yaw 0.0 :pitch -0.035 :log [] :keys []})
        field (JTextField.)
        panel (proxy [JPanel] []
                (paintComponent [g]
                  (let [canvas (.create g)]
                    (try (.scale canvas scale scale)
                         (view/draw canvas @state (System/currentTimeMillis))
                         (finally (.dispose canvas))))))
        aim! (fn [e]
               (let [mx (.getX e) my (.getY e) [u v] (:mouse @state)]
                 (when (and u (= "live" (:phase @state)) (.isFocusOwner panel))
                   (vswap! state update :yaw + (* 0.004 (- mx u)))
                   (vswap! state update :pitch #(max -0.75 (min 0.75 (- % (* 0.003 (- my v)))))))
                 (vswap! state assoc :mouse [mx my])))
        mouse (proxy [MouseAdapter] []
                (mouseEntered [e] (vswap! state assoc :mouse [(.getX e) (.getY e)]))
                (mouseExited [_] (vswap! state assoc :mouse nil))
                (mouseMoved [e] (aim! e))
                (mouseDragged [e] (aim! e))
                (mousePressed [e] (.requestFocusInWindow panel) (aim! e)
                  (vswap! state assoc :held (SwingUtilities/isLeftMouseButton e)))
                (mouseReleased [_] (vswap! state assoc :held false)))
        tick (fn []
               (let [now (System/currentTimeMillis)
                     {:keys [phase mouse last-input]} @state]
                 (when (and (= phase "live") (>= (- now (or last-input 0)) 30))
                   (let [[yaw moving cmds] (input @state now)
                         [mx my] mouse
                         w (.getWidth panel)
                         edge (if (and mx (.isFocusOwner panel) (< 0 my (.getHeight panel)))
                                (cond (< mx 22) -0.068 (> mx (- w 22)) 0.068 :else 0) 0)]
                     (when (and (:locked @state) (.isFocusOwner panel) (.isShowing panel) @pointer)
                       (let [loc (.getLocationOnScreen panel) u (quot w 2) v (quot (.getHeight panel) 2)]
                         (when (or (nil? mx) (> (abs (- u mx)) 70) (> (abs (- v my)) 70))
                           (vswap! state assoc :mouse [u v])
                           (.mouseMove ^java.awt.Robot @pointer (+ (.x loc) u) (+ (.y loc) v)))))
                     (vswap! state assoc :yaw (+ yaw edge) :moving moving :last-input now)
                     (when (some #{38 40} (:keys @state))
                       (vswap! state update :pitch #(max -0.75 (min 0.75 (+ % (if (some #{38} (:keys @state)) 0.025 -0.025))))))
                     (doseq [cmd cmds] (send! cmd))))
                 (.repaint panel)))]
    (doto panel
      (.setPreferredSize (Dimension. (int (* scale 960)) (int (* scale 540))))
      (.setFocusable true)
      (.setFocusTraversalKeysEnabled false)
      (.setCursor (if (java.awt.GraphicsEnvironment/isHeadless)
                    (Cursor/getDefaultCursor)
                    (.createCustomCursor (java.awt.Toolkit/getDefaultToolkit)
                      (java.awt.image.BufferedImage. 16 16 2) (java.awt.Point. 0 0) "aim")))
      (.addMouseListener mouse) (.addMouseMotionListener mouse)
      (.addFocusListener (proxy [FocusAdapter] []
                           (focusLost [_] (vswap! state assoc :keys [] :held false :mouse nil))))
      (.addKeyListener
        (proxy [KeyAdapter] []
          (keyPressed [e]
            (let [k (.getKeyCode e)]
              (when-not (some #{k} (:keys @state))
                (vswap! state update :keys conj k)
                (case k
                  9 (vswap! state update :stats-visible not)
                  32 (send! "начать раунд")
                  77 (if @pointer (vswap! state update :locked not)
                         (vswap! state note "Захват недоступен. Используйте стрелки."))
                  86 (vswap! state update :mute not)
                  49 (send! "взять первый")
                  50 (send! "взять второй")
                  82 (send! "перезарядить")
                  27 (send! "поставь на паузу")
                  80 (send! (if (= "paused" (:phase @state)) "продолжить игру" "поставь на паузу"))
                  10 (.requestFocusInWindow field)
                  nil))))
          (keyReleased [e]
            (vswap! state update :keys #(vec (remove #{(.getKeyCode e)} %)))))))
    (doto field
      (.setBackground (view/color "192633")) (.setForeground (view/color view/white))
      (.setCaretColor (view/color view/mint))
      (.setBorder (BorderFactory/createEmptyBorder 8 24 8 20))
      (.setFont (Font. "SansSerif" Font/PLAIN 15))
      (.addActionListener
        (action (fn []
                  (let [cmd (.getText field)]
                    (when-not (str/blank? cmd) (send! cmd))
                    (.setText field "") (.requestFocusInWindow panel))))))
    (send! "я you")
    (future
      (try (doseq [line (line-seq in)]
             (SwingUtilities/invokeLater
               (fn []
                 (let [old @state new (vswap! state receive line (System/currentTimeMillis))]
                   (when-not (:mute new)
                     (cond
                       (str/starts-with? line "beam you ") (sound/play bank (if (= 2 (get-in new [:gear :slot])) :ember :volt))
                       (and (str/starts-with? line "beam ") (str/ends-with? line " you")) (sound/play bank :hurt)
                       (> (get-in new [:gear :reload] 0) (get-in old [:gear :reload] 0)) (sound/play bank :reload)))))))
           (finally (SwingUtilities/invokeLater #(vswap! state note "Соединение закрыто")))))
    [panel field (Timer. 16 (action tick))]))

(defn window [socket]
  (let [frame (JFrame. "Sector 07")
        bounds (.getMaximumWindowBounds (java.awt.GraphicsEnvironment/getLocalGraphicsEnvironment))
        scale (min 1.35 (/ (- (.height bounds) 84) 540.0) (/ (- (.width bounds) 20) 960.0))
        [panel field timer] (controls socket scale)]
    (doto frame (.setDefaultCloseOperation JFrame/EXIT_ON_CLOSE)
      (.add panel BorderLayout/CENTER) (.add field BorderLayout/SOUTH)
      (.setResizable false) (.pack) (.setLocationRelativeTo nil) (.setVisible true))
    (.requestFocusInWindow panel)
    (.start timer)))

(defn -main [& _]
  (let [{:keys [port]} (net/start 0)]
    (println "TCP 127.0.0.1" port)
    (try
      (bots port)
      (let [sock (doto (Socket. "127.0.0.1" port) (.setTcpNoDelay true))]
        (SwingUtilities/invokeAndWait #(window sock)))
      (catch Exception e (println "Ошибка запуска:" (.getMessage e)) (System/exit 1)))))
