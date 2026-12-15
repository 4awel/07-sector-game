(ns arena.main
  (:require [arena.server :as net] [arena.view :as view] [clojure.string :as str])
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
      "map" (assoc s :rows (str/split a #"/"))
      "online" (assoc s :online (parse-long a))
      "state" (let [wins (parse-long b)
                    losses (parse-long c)
                    players (mapv (fn [[id x y h]] [id (parse-long x) (parse-long y) (parse-long h)])
                                  (partition 4 more))
                    new-match? (and (= "live" a)
                                    (= 3 (max (or (:wins s) 0) (or (:losses s) 0)))
                                    (zero? wins) (zero? losses))]
                (assoc s :phase a :wins wins :losses losses :players players
                       :stats (if new-match? empty-stats (or (:stats s) empty-stats))))
      "beam" (let [[u v hit] more
                   players (:players s)
                   target-hp (some (fn [[id _ _ hp]] (when (= id hit) hp)) players)
                   shooter-hp (some (fn [[id _ _ hp]] (when (= id "you") hp)) players)
                   player-shot? (= a "you")
                   successful-hit? (and player-shot? (not= hit "-"))
                   damage (if player-shot? 25 12)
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
      "chat" (note s (str a " · " (str/join " " (concat [b c] more))))
      "error" (note s (subs line 6))
      s)))

(def moves {87 "вверх" 83 "вниз" 65 "влево" 68 "вправо"})
(defn action [f] (reify ActionListener (actionPerformed [_ _] (f))))
(defn controls [socket scale]
  (let [in (net/reader socket) out (net/writer socket)
        send! #(.println out (str %))
        state (volatile! {:online 0 :wins 0 :losses 0 :aim [460 375] :stats empty-stats :stats-visible false :log ["Enter · Введите команду, например «скажи кто здесь»"] :keys []})
        field (JTextField.)
        panel (proxy [JPanel] []
                (paintComponent [g]
                  (let [canvas (.create g)]
                    (try (.scale canvas scale scale)
                         (view/draw canvas @state (System/currentTimeMillis))
                         (finally (.dispose canvas))))))
        aim! (fn [e] (vswap! state assoc :aim [(int (/ (.getX e) scale)) (int (/ (.getY e) scale))]))
        mouse (proxy [MouseAdapter] []
                (mouseMoved [e] (aim! e))
                (mouseDragged [e] (aim! e))
                (mousePressed [e] (.requestFocusInWindow panel) (aim! e)
                  (vswap! state assoc :held (SwingUtilities/isLeftMouseButton e)))
                (mouseReleased [_] (vswap! state assoc :held false)))
        tick (fn []
               (let [{:keys [phase keys held aim]} @state
                     [x y] aim]
                 (when (= phase "live")
                   (when-let [dir (moves (last (filter moves keys)))] (send! (str "иди " dir)))
                   (when (and held (<= 0 x 919) (<= 76 y 675))
                     (send! (str "стреляй в " (quot x 40) " " (quot (- y 76) 40)))))
                 (.repaint panel)))]
    (doto panel
      (.setPreferredSize (Dimension. (int (* scale 920)) (int (* scale 752))))
      (.setFocusable true)
      (.setCursor (Cursor/getPredefinedCursor Cursor/CROSSHAIR_CURSOR))
      (.addMouseListener mouse) (.addMouseMotionListener mouse)
      (.addFocusListener (proxy [FocusAdapter] []
                           (focusLost [_] (vswap! state assoc :keys [] :held false))))
      (.addKeyListener
       (proxy [KeyAdapter] []
         (keyPressed [e]
           (let [k (.getKeyCode e)]
             (when-not (some #{k} (:keys @state))
               (vswap! state update :keys conj k)
               (case k
                 32 (send! "начать раунд")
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
             (SwingUtilities/invokeLater #(vswap! state receive line (System/currentTimeMillis))))
           (finally (SwingUtilities/invokeLater #(vswap! state note "Соединение закрыто")))))
    [panel field (Timer. 35 (action tick))]))

(defn window [socket]
  (let [frame (JFrame. "Sector 07")
        bounds (.getMaximumWindowBounds (java.awt.GraphicsEnvironment/getLocalGraphicsEnvironment))
        scale (min 1.0 (/ (- (.height bounds) 84) 752.0) (/ (- (.width bounds) 20) 920.0))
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
