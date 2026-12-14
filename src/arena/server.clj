(ns arena.server
  (:require [arena.game :as g] [clojure.java.io :as io] [clojure.string :as str])
  (:import [java.net ServerSocket InetAddress SocketException]
           [java.io PrintWriter]))

(defn writer [socket] (PrintWriter. (io/writer socket :encoding "UTF-8") true))
(defn reader [socket] (io/reader socket :encoding "UTF-8"))
(def map-line (str "map " (str/join "/" g/board)))

(defn publish [queue recipients lines]
  ;; Clojure defers agent sends until commit, including on transaction retries.
  (send-off queue
    (fn [_]
      (doseq [^PrintWriter out recipients line lines] (.println out (str line)))
      nil)))

(defn roster [clients] (str "online " (count clients)))

(defn request [{:keys [world clients queue]} id out line]
  (let [[op :as cmd] (g/parse-command line)
        now (System/currentTimeMillis)]
    (dosync
      (cond
        (= op :look) (publish queue [out] [(g/snapshot @world) "turn"])
        (= op :map) (publish queue [out] [map-line])
        (nil? op) (publish queue [out] ["error неизвестная команда"])
        (and (= op :start) (< (count @clients) 4))
        (publish queue [out] ["error ждём подключения ботов"])
        :else
        (let [[next-state events] (g/step @world id cmd now)
              changed (not= next-state @world)]
          (when changed (ref-set world next-state))
          (when (or changed (seq events))
            (publish queue (vals @clients)
                     (cond-> events changed (conj (g/snapshot next-state))))))))))

(defn serve [{:keys [clients queue world] :as server} socket]
  (with-open [sock socket in (reader sock) out (writer sock)]
    (.setTcpNoDelay sock true)
    (let [id (second (re-matches #"я (you|fox|ivy|max)" (or (.readLine in) "")))]
      (if (dosync
            (when (and id (not (contains? @clients id)))
              (alter clients assoc id out)
              (publish queue [out] [map-line (g/snapshot @world)])
              (publish queue (vals @clients) [(roster @clients)])
              true))
        (try
          (println "TCP +" id)
          (doseq [line (line-seq in)] (request server id out line))
          (finally
            (dosync
              (alter clients dissoc id)
              (when (= "live" (:phase @world)) (alter world assoc :phase "paused"))
              (publish queue (vals @clients) [(roster @clients) (g/snapshot @world)]))))
        (.println out "error имя занято или неизвестно")))))

(defn start [port]
  (let [listener (ServerSocket. port 8 (InetAddress/getByName "127.0.0.1"))
        server {:world (ref g/initial) :clients (ref {}) :queue (agent nil)
                :listener listener :port (.getLocalPort listener)}]
    (future
      (try (while (not (.isClosed listener))
             (let [socket (.accept listener)]
               (future (try (serve server socket)
                            (catch SocketException _ nil)
                            (catch java.io.IOException e (println (.getMessage e)))))))
           (catch SocketException _ nil)))
    server))
