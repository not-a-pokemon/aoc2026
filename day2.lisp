; (with-open-file (input "input2.txt")
;   (let ((s (read-line input)) (z 0))
;     (loop :for i :across s :do
;           (incf z)
;           (loop :while (char/= (char "roygbv" (mod z 6)) i)
;                 :do (incf z)))
;     (format t "~D~%" z)))


(with-open-file (input "input2.txt")
  (let ((s (read-line input)) (z 0) (c (make-array 6 :initial-element 0)))
    (loop :for i :across s
          :do (incf (aref c (position i "roygbv"))))
    (loop :until (every #'zerop c)
          :as x := (loop :for i :from 0 :below 6
                         :unless (zerop (aref c (mod (- z i) 6)))
                         :return i) 
          :do
          (decf (aref c (mod (- z x) 6)))
          (incf z (- 6 x)))
    (format t "~D~%" z)))
