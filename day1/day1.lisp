;; PART ONE

(defparameter *nums* (make-hash-table))

(with-open-file (stream "day1/input.txt")
  (loop for line = (read-line stream nil)
       while line
       for n = (parse-integer line :junk-allowed t)
       do (let ((n (parse-integer line :junk-allowed t)))
            (incf (gethash n *nums* 0)))))

; Thank you stack overflow lmao https://stackoverflow.com/a/10920695
; (defun hash-table-alist (table)
;   "Returns an association list containing the keys and values of hash table TABLE."
;   (let ((alist nil))
;     (maphash (lambda (k v)
;                (push (cons k v) alist))
;              table)
;     alist))


; (let ((top-three (subseq (sort (hash-table-alist *nums*) #'> :key #'cdr) 0 3)))
;   (destructuring-bind (one two three) top-three
;     (format t "Top numbers: ~d~%, ~d~%, and ~d~%" one two three)))
;     ; (format t "Result: ~d~%" (* one two three))))

; Getting the hang of it maybe? lmao
(let* ((frequencies (loop for k being the hash-keys of *nums*
                         using (hash-value v)
                         collect (cons k v)))
       (top-three (subseq (sort frequencies #'> :key #'cdr) 0 3)))
  (destructuring-bind (a b c) (mapcar #'car top-three)
    (format t "Top numbers: ~d~% ~d~% and ~d~%" a b c)
    (format t "Result: ~d~%" (* a b c))))


;; END PART ONE

;; PART TWO

(let* ((frequencies (loop for k being the hash-keys of *nums*
                          using (hash-value v)
                          collect (cons k v)))
       (least-frequent (subseq (sort frequencies #'< :key #'cdr) 0 3)))
  (destructuring-bind (a b c) (mapcar #'car least-frequent)
    (format t "Least frequent and result: ~d~%, ~d~%, and ~d~%, result: ~d~%" a b c (* a b c))))
