(asdf:load-system "cl-ppcre")

(defmacro recase (match submatches string &rest c)
  (let ((%string (gensym))
        (%b (gensym)))
    `(let ((,%string ,string))
       (block ,%b
              ,@(loop :for i :in c
                      :collect `(multiple-value-bind (,match ,submatches) (cl-ppcre:scan-to-strings ,(caar i) ,%string)
                                  (declare (ignorable ,match ,submatches))
                                  (when ,match
                                    (return-from ,%b (progn ,@(cdr i))))))))))

(with-open-file (input "input7.txt")
  (let ((a nil)
        (b nil)
        (h (make-hash-table :test #'equal)))
    (flet ((id (x)
             (let ((q (gethash x h)))
               (if q
                 q
                 (setf (gethash x h) (hash-table-count h))))))
      (id "-")
      (loop :for s := (read-line input nil)
            :while s :do
            (recase
              m q s
              (("^([a-zA-Z]+) is at ([0-9]+),([0-9]+)$")
               (push (make-array 1000 :initial-element 0) a)
               (setf (aref (car a) (id (aref q 0))) -1
                     (aref (car a) (id "-"))        (parse-integer (aref q 1)))
               (push (make-array 1000 :initial-element 0) b)
               (setf (aref (car b) (id (aref q 0))) -1
                     (aref (car b) (id "-"))        (parse-integer (aref q 2))))
              (("^([a-zA-Z]+) is between ([a-zA-Z]+) and ([a-zA-Z]+)$")
               (push (make-array 1000 :initial-element 0) a)
               (setf (aref (car a) (id (aref q 0))) 2
                     (aref (car a) (id (aref q 1))) -1
                     (aref (car a) (id (aref q 2))) -1)
               (push (make-array 1000 :initial-element 0) b)
               (setf (aref (car b) (id (aref q 0))) 2
                     (aref (car b) (id (aref q 1))) -1
                     (aref (car b) (id (aref q 2))) -1))
              (("^([a-zA-Z]+) is ([+-][0-9]+),([+-][0-9]+) from ([a-zA-Z]+)$")
               (push (make-array 1000 :initial-element 0) a)
               (setf (aref (car a) (id (aref q 0))) -1
                     (aref (car a) (id (aref q 3))) 1
                     (aref (car a) (id "-"))        (parse-integer (aref q 1)))
               (push (make-array 1000 :initial-element 0) b)
               (setf (aref (car b) (id (aref q 0))) -1
                     (aref (car b) (id (aref q 3))) 1
                     (aref (car b) (id "-"))        (parse-integer (aref q 2))))
              (("")
               (error "can't parse: ~A~%" s))))
      (flet ((gaussian
               (l)
               (loop :with i := 1
                     :for (c . cs) :on l
                     :while (< i 1000)
                     :do
                     (tagbody
                       start
                       (when (zerop (aref c i))
                         (loop :for d :in cs :do
                               (unless (zerop (aref d i))
                                 (loop :for j :below 1000 :do
                                       (rotatef (aref c j) (aref d j)))
                                 (return))))
                       (if (zerop (aref c i))
                         (progn (incf i) (go start))
                         (loop :for d :in cs
                               :unless (zerop (aref d i)) :do
                               (let* ((q (lcm (aref d i) (aref c i)))
                                      (qc (/ q (aref c i)))
                                      (qd (/ q (aref d i))))
                                 (loop :for j :from 0 :below 1000 :do
                                       (setf (aref d j) (- (* (aref c j) qc)
                                                           (* (aref d j) qd)))))))))
               (loop :for (c . cs) :on (reverse l)
                     :as w := (loop :for i :from 1 :below 1000
                                    :unless (zerop (aref c i))
                                    :return i)
                     :when w :do
                     (loop :for d :in cs
                           :unless (zerop (aref d w)) :do
                           (let* ((q (lcm (aref d w) (aref c w)))
                                  (qc (/ q (aref c w)))
                                  (qd (/ q (aref d w))))
                             (loop :for j :from 0 :below 1000 :do
                                   (setf (aref d j) (- (* (aref c j) qc)
                                                       (* (aref d j) qd))))))))
             (answer
               (l x)
               (loop :with z := (id x)
                     :for c :in l
                     :when (loop :for j :from 1 :below 1000
                                 :always (or (= j z) (zerop (aref c j))))
                     :return (/ (aref c 0) (aref c z) -1))))
        (gaussian a)
        (gaussian b)
        (format t "Shovel: ~D,~D~%" (answer a "SHOVEL") (answer b "SHOVEL"))
        (format t "X: ~D,~D~%" (answer a "X") (answer b "X"))))))
