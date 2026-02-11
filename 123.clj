(ns plotter.core)

(def point number?)
(def distance number?)
(def angle number?)

(defn position [x y] {:x x :y y})
(defn plotter-state [position angle color carriage-state]
  {:position position
   :angle angle
   :color color
   :carriage-state carriage-state})

(def colors #{:black :red :green})
(def carriage-states #{:up :down})

(defn printer [s]
  (println s))

(defn draw-line [prt from to color]
  (prt (format "...Чертим линию из (%s, %s) в (%s, %s) используя %s цвет."
               (:x from) (:y from) (:x to) (:y to) (name color))))

(defn calc-new-position [distance angle current]
  (let [angle-in-rads (* angle (/ Math/PI 180.0))
        x (+ (:x current) (* distance (Math/cos angle-in-rads)))
        y (+ (:y current) (* distance (Math/sin angle-in-rads)))]
    (position (Math/round x) (Math/round y))))

(defn move [prt distance state]
  (let [new-pos (calc-new-position distance (:angle state) (:position state))]
    (if (= (:carriage-state state) :down)
      (draw-line prt (:position state) new-pos (:color state))
      (prt (format "Передвигаем на %s от точки (%s, %s)"
                   distance (:x (:position state)) (:y (:position state)))))
    (assoc state :position new-pos)))

(defn turn [prt angle state]
  (prt (format "Поворачиваем на %s градусов" angle))
  (update state :angle #(mod (+ % angle) 360.0)))

(defn carriage-up [prt state]
  (prt "Поднимаем каретку")
  (assoc state :carriage-state :up))

(defn carriage-down [prt state]
  (prt "Опускаем каретку")
  (assoc state :carriage-state :down))

(defn set-color [prt color state]
  (prt (format "Устанавливаем %s цвет линии." (name color)))
  (assoc state :color color))

(defn set-position [prt pos state]
  (prt (format "Устанавливаем позицию каретки в (%s, %s)."
               (:x pos) (:y pos)))
  (assoc state :position pos))

(defn draw-triangle [prt size state]
  (let [state (carriage-down prt state)
        state (reduce (fn [s _]
                        (-> s
                            (move prt size)
                            (turn prt 120.0)))
                      state
                      (range 3))]
    (carriage-up prt state)))

(defn draw-square [prt size state]
  (let [state (carriage-down prt state)
        state (reduce (fn [s _]
                        (-> s
                            (move prt size)
                            (turn prt 90.0)))
                      state
                      (range 4))]
    (carriage-up prt state)))

(defn init-state []
  (plotter-state (position 0.0 0.0) 0.0 :black :up))

(defn run []
  (let [prt printer
        s0 (init-state)
        s1 (draw-triangle prt 100.0 s0)
        s2 (set-position prt (position 10.0 10.0) s1)
        s3 (set-color prt :red s2)]
    (draw-square prt 80.0 s3)))
