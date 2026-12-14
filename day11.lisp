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

(defun merge-intervals (intervals)
  (let ((h (make-hash-table :test #'equal)))
    (loop :for (l r n) :in intervals :do
          (if (gethash (cons l r) h)
            (incf (gethash (cons l r) h) n)
            (setf (gethash (cons l r) h) n)))
    (loop :for k :being :the :hash-key :of h
          :collect (list (car k) (cdr k) (gethash k h)))))

(with-open-file (input "input11.txt")
  (let ((ops) (intervals) (intervals-swap) (inf (expt 10 18)))
    (loop :for s := (read-line input nil)
          :while s :do
          (recase
            m q s
            (("^acc = (acc|[+-]?[0-9]+) ([+-]) (acc|[+-]?[0-9]+)(| if acc ([<>]) ([+-]?[0-9]+))$")
             (push q ops))
            (("")
             (format t "didn't match: ~A~%" s))))
    (setf intervals (list (list (- inf) inf 1)))
    (loop :for q :in (reverse ops) :for qc :from 0 :do
          (labels ((f (s acc)
                     (if (string= s "acc")
                       acc
                       (parse-integer s)))
                   (g (x)
                     (if (or (not (aref q 4))
                             (h x))
                       (funcall (if (string= (aref q 1) "+") #'+ #'-)
                                (f (aref q 0) x)
                                (f (aref q 2) x))
                       x))
                   (h (x)
                     (funcall (if (string= (aref q 4) "<") #'< #'>)
                              x
                              (f (aref q 5) x)))
                   (o (x y n)
                     (if (<= x y)
                       (list x y n)
                       (list y x n))))
            (loop :for (l r n) :in intervals :do
                  (if (aref q 4)
                    (if (eq (h l)
                            (h r))
                      (push (o (g l) (g r) n) intervals-swap)
                      (let ((mid (parse-integer (aref q 5))))
                        (when (/= l mid)
                          (push (o (g l) (g (1- mid)) n) intervals-swap))
                        (push (o (g mid) (g mid) n) intervals-swap)
                        (when (/= r mid)
                          (push (o (g (1+ mid)) (g r) n) intervals-swap))))
                    (push (o (g l) (g r) n) intervals-swap)))
            ; (format t "~D: ~D~%" qc (length intervals-swap))
            (setf intervals (merge-intervals intervals-swap)
                  intervals-swap nil)))
    ; (format t "~A~%" intervals)
    (format t "~A~%" (loop :for (l r n) :in intervals
                           :when (<= l 2026 r) :sum n))))
