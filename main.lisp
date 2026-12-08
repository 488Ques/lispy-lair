(in-package :lispy-lair)

(defclass terrain ()
  ())

(defclass floor-terrain (terrain)
  ())

(defclass wall-terrain (terrain)
  ())

(defclass tile ()
  ((terrain
    :initarg :terrain
    :accessor tile-terrain)
   (actor
    :initarg :actor
    :initform nil
    :accessor tile-actor)))

(defclass player ()
  ((position
    :documentation "A cons cell (x . y) that represents the player's coordinates."
    :initarg :position
    :initform nil
    :accessor player-position)))

(defun boundary-p (y x height width)
  (or (eql y 0) (eql y (1- height))
      (eql x 0) (eql x (1- width))))

(defun make-map (height width)
  (let ((map (make-array (list height width))))
    (dotimes (y height)
      (dotimes (x width)
	(let* ((terrain-type (if (boundary-p y x height width)
				 'wall-terrain
				 'floor-terrain))
	       (terrain (make-instance terrain-type))
	       (tile (make-instance 'tile :terrain terrain)))
	  (setf (aref map y x) tile))))
    map))

(defun free-tile-p (map position)
  (let* ((dimensions (array-dimensions map))
	 (height (first dimensions))
	 (width (second dimensions))
	 (y (cdr position))
	 (x (car position))
	 (tile (aref map y x))
	 (terrain (tile-terrain tile))
	 (actor (tile-actor tile)))
    (and (>= y 0) (>= x 0)
	 (<= (1+ y) height) (<= (1+ x) width)
	 (typep terrain 'floor-terrain)
	 (eq actor nil))))

(defun place-player (player map position)
  (when (free-tile-p map position)
    (setf (player-position player) position)
    (let* ((y (cdr position))
	   (x (car position))
	   (tile (aref map y x)))
      (setf (tile-actor tile) player))
    t))

(defparameter *map* (make-map 8 12))
(defparameter *player* (make-instance 'player))
