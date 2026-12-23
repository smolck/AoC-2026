(defun inp-to-array (input-str)
  (let* ((input-list (uiop:split-string input-str :separator '(#\Newline)))
         (input (mapcar (lambda (s) (coerce s 'list)) input-list))
         (rows (length input))
         (cols (length (car input)))
         (arr (make-array (list rows cols) :initial-element 5))) ; use 5 for garbage char so we know if things went wrong
      (loop for row below rows do
              (loop for col below cols do
                    (let ((v (nth col (nth row input))))
                      (setf (aref arr row col) (if (char= v #\#) 1 0)))))
    arr))

(defparameter *test-input* #2A((1 1 1 1 1)
                               (1 1 1 1 1)
                               (1 1 1 1 1)
                               (1 1 1 1 1)
                               (1 1 1 1 1)))
(defparameter *test-input2* (inp-to-array (format nil "#.###~%.##.#~%##.##~%.#.#.~%.##.#")))
(defparameter *test-input3* (inp-to-array (format nil "#.#.#~%.....~%#.#.#~%.....~%#.#.#")))

; tl -> top left
(defun coords-for-square (tl-row tl-col size)
  ; Stupid but more readable for me so fAwK oFf
  (let* ((y tl-row)
         (x tl-col)
         (x2 (+ x size))
         (y2 (+ y size)))
    (list (list y x2) (list y2 x) (list y2 x2))))

(defun count-squares (inp)
  (let ((sq 0))
    (destructuring-bind (rows cols) (array-dimensions inp)
      (loop for row below rows do
            (loop for col from 0 below cols do
                  (loop for size from 1 below cols do
                        (destructuring-bind ((row1 col1) (row2 col2) (row3 col3)) (coords-for-square row col size)
                          (when (and (< (max row1 row2 row3) rows)
                                     (< (max col1 col2 col3) cols))
                            (when (= 1 (aref inp row col)
                                     (aref inp row1 col1)
                                     (aref inp row2 col2)
                                     (aref inp row3 col3))
                              (incf sq))))))))
    sq))

; (count-squares *test-input*) => 30
; (count-squares *test-input2*) => 1
; (count-squares *test-input3*) => 5

(count-squares (inp-to-array (format nil "~{~a~^~%~}" (uiop:read-file-lines "input3.txt"))))

; PART TWO
; Now we need to allow for rotated squares, kill me pls

(defun diagonal-coords-for-square (rows cols tly tlx)
  (loop for dx from 1 to (min tly (- cols tlx 2)) 
         append (loop for dy from 1 to (min (- rows tly 1) (- cols tlx dx 1)) 
                      collect (let* ((try (+ tly dy))
                                     (trx (+ tlx dx))

                                     ; 90 degree rotate
                                     (bly (- tly dx))
                                     (blx (+ tlx dy))

                                     (bry (- (+ tly dy) dx))
                                     (brx (+ tlx dx dy)))
                                (list (list try trx) (list bly blx) (list bry brx))))))


; Yeah AI wrote this fucking shit bro wtf
(defun count-squares-diagonally (inp)
  (destructuring-bind (rows cols) (array-dimensions inp)
    (loop for row downfrom (1- rows) to 0
          sum (loop for col below cols
                    sum (loop for coords in (diagonal-coords-for-square rows cols row col)
                              count (destructuring-bind ((row1 col1) (row2 col2) (row3 col3)) coords
                                      (= 1
                                         (aref inp row col)
                                         (aref inp row1 col1)
                                         (aref inp row2 col2)
                                         (aref inp row3 col3))))))))

(+ (count-squares *test-input*) (count-squares-diagonally *test-input*))

(let* ((formatted-inp (format nil "~{~a~^~%~}" (uiop:read-file-lines "input3.txt")))
       (inp (inp-to-array formatted-inp)))
  (format t "total: ~a" (+ (count-squares inp) (count-squares-diagonally inp))))
