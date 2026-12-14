(defun colon-read (f)
  (let ((s (read-line f)))
    (subseq s (+ 2 (position #\: s)))))

(with-open-file (input "input8.txt")
  (let* ((seed (colon-read input))
         (a (+ (parse-integer (colon-read input)) 100000000000000))
         (b    (parse-integer (colon-read input))))
    (labels ((f (x)
                (cond
                  ((< x (length seed))
                   (aref seed x))
                  (t
                    (let ((l 0)
                          (r 100000000))
                      (loop :while (< (1+ l) r)
                            :as d := (floor (+ l r) 2) :do
                            (if (<= (+ (length seed) (/ (* d (1+ d)) 2)) x)
                              (setf l d)
                              (setf r d)))
                      (let ((z (- x (+ (length seed) (/ (* l (1+ l)) 2)))))
                        (assert (>= z 0))
                        (f (- (* 2 l) z))))))))
      (loop :for i :from (1- a) :repeat b :do
            (format t "~C" (f i)))
      (terpri))))
