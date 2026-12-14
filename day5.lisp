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

(with-open-file (input "input5.txt")
  (let ((b (cl-ppcre:split " " (read-line input)))
        (rs (make-hash-table)))
    (labels ((n
               (x b)
               (recase
                 m q b
                 (("^\\[([0-9]+)\\]$")
                  (+ (parse-integer (aref q 0))
                     (* x (expt 10 (length (aref q 0))))))
                 (("^\\[\\*([0-9]+)\\]$")
                  (* x (parse-integer (aref q 0))))
                 (("^\\[/([0-9]+)\\]$")
                  (floor x (parse-integer (aref q 0))))
                 (("^\\[([0-9]+)->([0-9]+)\\]$")
                  (parse-integer (cl-ppcre:regex-replace-all (aref q 0) (princ-to-string x) (aref q 1))))
                 (("\\[oct\\]")
                  (loop :with s := 0
                        :until (zerop x)
                        :do (setf s (+ (* 10 s) (mod x 8))
                                  x (floor x 8))
                        :finally (return s)))
                 (("\\[bksp\\]")
                  (floor x 10))))
             (g (x z)
               (setf (gethash x rs) z)
               (unless (zerop z)
                 (loop :for i :in b :do
                       (g (n x i) (1- z)))))
             (g2 (x)
               (unless (gethash x rs)
                 (setf (gethash x rs) t)
                 (loop :for i :in b
                       :as c := (n x i)
                       :when (< c 10000)
                       :do (g2 c)))))
      ; (loop :for i :from 0 :to 100 :do
      ;       (loop :for j :in b :do
      ;             (format t "~A ~A => ~A~%" i j (n (princ-to-string i) j))))
      (g2 0)
      (loop :for i :being :the :hash-keys :of rs
            :sum i :into r
            :finally (format t "~D~%" r))
      ; (loop :for i :being :the :hash-keys :of rs
      ;       :do (format t "~A~%" i))
      ; (format t "~D~%" (hash-table-count rs))
      )))
