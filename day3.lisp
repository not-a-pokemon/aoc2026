; (with-open-file (input "input3.txt")
;   (let ((a (make-array 0 :adjustable t :fill-pointer t)))
;     (loop :for s := (read-line input nil)
;           :while s :do
;           (vector-push-extend s a))
;     (loop :with r := 0
;           :for i :from 0 :below (length a) :do
;           (loop :for k :from (1+ i) :below (length a) :do
;                 (loop :for q :from (- k i) :below (length (aref a 0))
;                       :as j := (- q (- k i))
;                       :when (char= #\#
;                                    (char (aref a k) j)
;                                    (char (aref a i) j)
;                                    (char (aref a k) q)
;                                    (char (aref a i) q)) :do
;                       (incf r)))
;           :finally (format t "~D~%" r))))

;; # (i,j)
;;      # (k,q)
;;
;;#

(with-open-file (input "input3.txt")
  (let ((a (make-array 0 :adjustable t :fill-pointer t)))
    (loop :for s := (read-line input nil)
          :while s :do
          (vector-push-extend s a))
    (flet ((at (x y) (if (and (< -1 x (length a))
                              (< -1 y (length (aref a 0))))
                       (char (aref a x) y)
                       #\.)))
      (loop :with r := 0
            :for i :from 0 :below (length a) :do
            (loop :for j :from 0 :below (length (aref a 0)) 
                  :when (char= #\# (at i j)) :do
                  (loop :for k :from (1+ i) :below (length a) :do
                        (loop :for q :from j :below (length (aref a 0))
                              :as x := (+ i (- q j))
                              :as y := (- j (- k i))
                              :as z := (+ k (- q j))
                              :as w := (- q (- k i))
                              :when (char= #\#
                                           (at i j)
                                           (at k q)
                                           (at x y)
                                           (at z w))
                              :do (incf r))))
            :finally (format t "~D~%" r)))))
