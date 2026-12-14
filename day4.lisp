(defun f (s)
  (loop :with n := (length s)
        :with ans := n
        :for i :from 1 :below n :while (= ans n) :do
        (loop :with a := (make-array i :initial-element #\?)
              :for j :from 0 :below n
              :as c := (char s j) :do
              (cond
                ((char= #\? c))
                ((char= #\? (aref a (mod j i)))
                 (setf (aref a (mod j i)) c))
                ((char/= (aref a (mod j i)) c)
                 (return)))
              :finally (setf ans i))
        :finally (return ans)))

(with-open-file (input "input4.txt")
  ; (loop :with total := 0
  ;       :for s := (read-line input nil)
  ;       :while s :do
  ;       (incf total (f s))
  ;       :finally (format t "~D~%" total))
  (format t "~D~%" (f (apply #'concatenate 'string
                             (loop :for s := (read-line input nil)
                                   :while s :collect s)))))
