(defparameter *waypoints*
  (loop for item in (coerce "roygbv" 'list)
        for index from 1
        collect (cons item index)))

(defun distance-to-next (current-waypoint prgm)
  (if (string= current-waypoint prgm)
    6
    (let ((prog-idx (cdr (assoc prgm *waypoints*)))
          (way-idx (cdr (assoc current-waypoint *waypoints*))))
      (if (> prog-idx way-idx)
        (- prog-idx way-idx)
        (+ (- 6 way-idx) prog-idx)))))

; (distance-to-next #\v #\b)

(defun prog-result (p)
  (loop for item in (coerce p 'list)
        and prev = #\r then item
        sum (distance-to-next prev item)))

;; (prog-result "roygbv") ; => 11
;; (prog-result "vbgyor") ; => 30
;; (prog-result "vvvvvv") ; => 35

(with-open-file (stream "day2/input.txt")
  (let ((p (read-line stream nil)))
    (format t "Result for part 1 is: ~d~%" (prog-result p))))

; Part two

(defun str-to-scores (s)
  (loop for item in (coerce s 'list)
        for value from 6 downto 1
        collect (cons item value)))

(defun scores (letter)
  (case letter
    (#\r (str-to-scores "roygbv"))
    (#\o (str-to-scores "oygbvr"))))

(defun score-for (letter)
  (case letter
    (#\r 6)
    (#\v 5)
    (#\b 4)
    (#\g 3)
    (#\y 2)
    (#\o 1)))

(defun rearrange-for-max-distance (p)
  (coerce (sort (coerce p 'list) #'> :key #'score-for) 'string))

(with-open-file (stream "day2/input.txt")
  (let* ((p (read-line stream nil))
         (p2 (rearrange-for-max-distance p)))
    (format t "Result for part 2 is: ~d~%" (prog-result p2))))

