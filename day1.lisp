; (defun h->l (h)
;   (loop :for i :being :the :hash-keys :of h
;         :collect (cons i (gethash i h))))

; (with-open-file (input "input.txt")
;   (loop :with h := (make-hash-table)
;         :for s := (read-line input nil) :while s :as a := (parse-integer s) :do
;         (if (gethash a h)
;           (incf (gethash a h))
;           (setf (gethash a h) 1))
;         :finally (format t "~D~%" (apply '* (mapcar #'car (subseq (sort (h->l h) #'(lambda (a b) (< (cdr a) (cdr b)))) 0 3))))))

(defun gather (a)
  (loop :with r
        :for i :in a
        :when (and r (eql (caar r) i))
        :do (incf (cdar r))
        :else :do (push (cons i 1) r)
        :finally (return r)))

(defun work (a)
  (loop :with x := '(0 . 0)
        :with y := '(0 . 0)
        :with z := '(0 . 0)
        :for i :in a :do
        (cond
          ((> (cdr i) (cdr x))
           (setf z y y x x i))
          ((> (cdr i) (cdr y))
           (setf z y y i))
          ((> (cdr i) (cdr z))
           (setf z i)))
        :finally (return (* (car x) (car y) (car z)))))

(with-open-file (input "input.txt")
  (format t "~D~%" (work (gather (sort (loop :for s := (read-line input nil)
                                             :while s
                                             :collect (parse-integer s)) #'<)))))

; Top solution in shell:
; cat input.txt | sort | uniq -c | sort -r | awk ' BEGIN { r = 1 } NR<4 { r *= $2 } END { print r } '
