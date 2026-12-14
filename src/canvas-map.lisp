;;;; src/canvas-map.lisp
;;;;
;;;; The world map shape of the canvas. Port of ratatui-widgets/src/canvas/map.rs. The coordinates
;;;; of the coasts are in world-data.lisp, which is generated from Ratatui's data.

(in-package #:tuilisp)

(deftype map-resolution ()
  "How many points draw a world map: :LOW (about 1000 points, the default) or :HIGH (about 5000,
best with the :BRAILLE marker). Ratatui's MapResolution."
  '(member :low :high))

(defparameter *map-resolution-names* '((:low . "Low") (:high . "High"))
  "The names of the map resolutions as Rust's strum prints and parses them.")

(defun map-resolution-string (resolution)
  "The name of RESOLUTION as Ratatui's Display shows it: \"Low\" or \"High\"."
  (check-type resolution map-resolution)
  (cdr (assoc resolution *map-resolution-names*)))

(defun parse-map-resolution (string)
  "The map resolution named STRING (as MAP-RESOLUTION-STRING prints it), or NIL if there is none."
  (car (rassoc string *map-resolution-names* :test #'string=)))

(defstruct (world-map (:constructor %make-world-map (resolution color))
                      (:copier nil)
                      (:predicate world-map-p))
  "A map of the world in the EPSG:4326 coordinate reference system: longitudes are the x
coordinates, from -180 to 180, and latitudes the y coordinates, from -90 to 90. Ratatui's Map."
  (resolution :low :type map-resolution :read-only t)
  (color :reset :read-only t))

(defun make-world-map (&key (resolution :low) (color :reset))
  "A shape that draws the world map with RESOLUTION (see MAP-RESOLUTION) and COLOR, a color
designator. Ratatui's Map."
  (check-type resolution map-resolution)
  (%make-world-map resolution (ensure-color color)))

(defmethod print-object ((map world-map) stream)
  (with-debug-output (map stream)
    (format stream "~S" (world-map-resolution map))))

(defun map-resolution-data (resolution)
  "The coordinates of the points that draw a map of RESOLUTION: a vector of double floats with the
longitude and the latitude of each point one after the other."
  (ecase resolution
    (:low +world-low-resolution+)
    (:high +world-high-resolution+)))

(defmethod draw-shape ((map world-map) painter)
  (draw-shape (%make-points (map-resolution-data (world-map-resolution map)) (world-map-color map))
              painter))
