(defun split-string (s c)
  (loop :with r
        :with a := 0
        :for i :from 0 :below (length s)
        :when (char= c (char s i)) :do
        (push (subseq s a i) r)
        (setf a (1+ i))
        :finally (push (subseq s a) r)
                 (return (nreverse r))))

(with-open-file (input "input6.txt")
  (let ((g (make-array 0 :adjustable t)))
    (loop :for s := (read-line input nil)
          :while s :do
          (destructuring-bind (l r) (split-string s #\-)
            (loop :with x := (parse-integer l)
                  :for j :in (split-string r #\,)
                  :as q := (parse-integer j) :do
                  (adjust-array g (max (length g) (1+ q) (1+ x)) :initial-element nil)
                  (push q (aref g x))
                  (push x (aref g q)))))
    ; (loop :for i :from 1 :below (length g) :do
    ;       (format t "~D: ~{~D~^, ~}~%" i (aref g i)))

    ; (loop :with c := (position-if #'(lambda (x) (= 2 (length x))) g)
    ;       :with a := (car (aref g c))
    ;       :with b := (cadr (aref g c))
    ;       :with r
    ;       :initially (push c r)
    ;       :while (and a b) :do
    ;       (setf c (find-if #'(lambda (x) (/= x c)) (intersection (aref g a) (aref g b))))
    ;       (let ((z (remove-if-not #'(lambda (x) (/= a b x)) (aref g c))))
    ;         ; (format t "~D ~A ~A~%" c (aref g c) z)
    ;         (setf a (car z)
    ;               b (cadr z)))
    ;       (push c r)
    ;       :finally (format t "~A ~D~%" r (nth (floor (length r) 2) r)))
    (flet ((distances
             (v)
             (let ((r (make-array (length g) :initial-element nil))
                   (q (list v)) 
                   (p))
               (setf (aref r v) 0)
               (loop :while (or p q) :do
                     (when (null q)
                       (setf q (nreverse p)
                             p nil))
                     (let ((x (pop q)))
                       (loop :for j :in (aref g x)
                             :unless (aref r j) :do
                             (setf (aref r j) (1+ (aref r x)))
                             (push j p))))
               r)))
      (loop :with c := (loop :for i :from 0 :below (length g)
                             :when (= 2 (length (aref g i)))
                             :collect i)
            :for a :in c :do
            (loop :with da := (distances a)
                  :for b :in c :do
                  (format t ":~D ~D~%" a b)
                  (let ((db (distances b)))
                    (unless (apply #'= (mapcar #'(lambda (x) (+ (aref da x)
                                                                (aref db x)))
                                               (aref g a)))
                      (loop :with n := (1+ (aref db a))
                            :with r := (make-array (list n n)
                                                   :initial-element nil)
                            :for i :from 1 :below (length g)
                            :when (aref g i) :do
                            (let ((x (floor (+ (aref da i) (aref db i) (- (1- n))) 2)))
                              (setf (aref r x (- (aref da i) x)) i)
                              (when (or (<= 1 i 3)
                                        (= i 2026))
                                (format t "~D -> ~D, ~D~%" i x (- (aref da i) x))))))))))))
