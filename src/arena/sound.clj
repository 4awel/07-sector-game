(ns arena.sound
  (:import [javax.sound.sampled AudioSystem AudioFormat Clip]
           [java.util Random]))

;; Generate short electronic effects once, with no external assets.
(defn samples [freq noise]
  (let [rng (Random. 7) data (byte-array 3200)]
    (dotimes [i (alength data)]
      (let [t (/ i 22050.0)
            tone (Math/sin (* 2 Math/PI freq t (Math/exp (* -5 t))))
            hiss (* noise (- (* 2 (.nextDouble rng)) 1) (Math/exp (* -40 t)))]
        (aset-byte data i (byte (* 30 (Math/exp (* -24 t)) (+ tone hiss))))))
    data))

(defn open-bank []
  (try
    (into {} (for [[name freq noise] [[:volt 410 1.7] [:ember 197 1.9] [:hurt 121 0.6] [:reload 1170 0.1]]]
               (let [clip (AudioSystem/getClip) data (samples freq noise)]
                 (.open clip (AudioFormat. 22050.0 8 1 true false) data 0 (alength data))
                 [name clip])))
    (catch Exception _ {})))

(defn play [bank key]
  (when (realized? bank)
    (when-let [^Clip clip (get @bank key)]
      (.stop clip) (.setFramePosition clip 0) (.start clip))))
