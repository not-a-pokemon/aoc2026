;; heap
(defclass heap ()
  ((data :initarg :data :type vector :accessor heap-data :initform (make-array 0 :adjustable t :fill-pointer t))
   (compare :initarg :compare :initform #'< :accessor heap-compare)))

(defun make-empty-heap (&key (element-type t) (compare #'<))
  (make-instance 'heap
                 :data (make-array 0 :adjustable t :fill-pointer t :element-type element-type)
                 :compare compare))

(defmethod heap-empty-p ((heap heap))
  (zerop (length (heap-data heap))))

(defmethod heap-top ((heap heap))
  (if (heap-empty-p heap)
    (error "cannot take the top of an empty heap")
    (aref (heap-data heap) 0)))

(defmethod heap-p ((heap heap))
  (let ((hd (heap-data heap)) (cmp (heap-compare heap)))
    (loop for i from 1 below (length hd)
          never (funcall cmp (aref hd (floor (1- i) 2)) (aref hd i)))))

(defmethod heap-insert ((heap heap) value)
  (let ((hd (heap-data heap)) (cmp (heap-compare heap)))
    (vector-push-extend value hd)
    (loop with i = (1- (length hd))
          while (and (plusp i)
                     (funcall cmp (aref hd (floor (1- i) 2)) (aref hd i)))
          do (progn (rotatef (aref hd i) (aref hd (floor (1- i) 2)))
                    (setf i (floor (1- i) 2))))))

(defun max-using-compare (a b cmp)
  "Because MAX does not support a different `cmp' than #'<"
  (if (funcall cmp a b) b a))

(defmethod heap-remove-top ((heap heap))
  (let ((hd (heap-data heap)) (cmp (heap-compare heap)))
    (rotatef (aref hd 0) (aref hd (1- (length hd))))
    (vector-pop hd)
    (let ((i 0))
      (loop while (and (< (+ 2 (* 2 i)) (length hd))
                       (funcall cmp (aref hd i)
                                (max-using-compare (aref hd (+ 2 (* 2 i)))
                                                   (aref hd (+ 1 (* 2 i)))
                                                   cmp)))
            do (rotatef (aref hd i)
                        (aref hd (setf i (if (funcall cmp
                                                      (aref hd (+ 1 (* 2 i)))
                                                      (aref hd (+ 2 (* 2 i))))
                                           (+ 2 (* 2 i))
                                           (+ 1 (* 2 i)))))))
      (loop while (and (< (+ 1 (* 2 i)) (length hd))
                       (funcall cmp (aref hd i) (aref hd (+ 1 (* 2 i)))))
            do (progn (rotatef (aref hd i)
                               (aref hd (+ 1 (* 2 i))))
                      (setf i (+ 1 (* 2 i))))))))

;; solution
(asdf:load-system "cl-ppcre")

(defun scan-grid (input)
  (loop :with a
        :with c := 0
        :for s := (read-line input nil) :do
        (when (null s)
          (return a))
        (when (and a (zerop (length s)))
          (return a))
        (unless (zerop (length s))
          (unless a
            (setf a (make-array (list (length s) (length s)))))
          (loop :for j :below (length s) :do
                (setf (aref a c j) (char s j)))
          (incf c))
        :finally (return a)))

(defun distances (g)
  (let* ((n (array-dimension g 0))
         (m (array-dimension g 1))
         (half (floor n 2))
         ;; <order: U L D R>
         (ps (list (list 0 half 'u)
                   (list half 0 'l)
                   (list (1- n) half 'd)
                   (list half (1- m) 'r)))
         (r (make-hash-table :test #'equal))
         (d (make-array (array-dimensions g))))
    (labels ((dfs (x y dist)
               (unless (aref d x y)
                 (setf (aref d x y) dist)
                 (loop :for (xd . yd) :in '((0 . 1) (1 . 0) (0 . -1) (-1 . 0))
                       :as xt := (+ xd x)
                       :as yt := (+ yd y)
                       :when (and (< -1 xt n)
                                  (< -1 yt m)
                                  (char= #\. (aref g xt yt))) :do
                       (dfs xt yt (1+ dist))))))
      (loop :for ((x1 y1 w1) . xs) :on ps :do
            (dotimes (i n)
              (dotimes (j m)
                (setf (aref d i j) nil)))
            (dfs x1 y1 0)
            (loop :for (x2 y2 w2) :in xs
                  :as dist := (aref d x2 y2) :do
                  (when dist
                    (push (cons (list x2 y2 w2) dist) (gethash (list x1 y1 w1) r))
                    (push (cons (list x1 y1 w1) dist) (gethash (list x2 y2 w2) r)))))
      r)))

(defun scan-room (input)
  (loop :for s := (read-line input nil)
        :while s :do
        (multiple-value-bind (match submatches) (cl-ppcre:scan-to-strings "Room \"(.)\"" s)
          (when match
            (let ((grid-re (scan-grid input))
                  (grid-mu (scan-grid input)))
              (return (list (char (aref submatches 0) 0) grid-re grid-mu (distances grid-mu))))))))

(defun <=> (x y z)
  (and (if (zerop x)
         (zerop y)
         (not (zerop y)))
       (if (= x z)
         (= y z)
         (/= y z))))

(let* ((rs (with-open-file (input "input12.txt")
             (loop :for r := (scan-room input)
                   :while r
                   :collect r)))
       (fragment-size (array-dimension (cadar rs) 0))
       (n-expansions 9)
       ; (expanded-grid-size (expt fragment-size n-expansions))
       )
  ; (dolist (i rs)
  ;   (format t "~{~A~%~}" i))
  (dotimes (e n-expansions)
    (loop :for i :in rs
          :for j :in (mapcar #'(lambda (cur)
                                 (let* ((q (make-empty-heap
                                             :compare #'(lambda (x y)
                                                          (> (cdr x) (cdr y)))))
                                        (ds (make-hash-table :test #'equal))
                                        (ds-flat (make-hash-table :test #'equal))
                                        (r (make-hash-table :test #'equal))
                                        (ps)
                                        (u     '(u l d r))
                                        (opposite '(d r u l))
                                        (x-off '(-1 0 1 0))
                                        (y-off '(0 -1 0 1)))
                                   (loop :for i :below fragment-size :do
                                         (push (list 0 i 'u) ps)
                                         (push (list i 0 'l) ps)
                                         (push (list (1- fragment-size) i 'd) ps)
                                         (push (list i (1- fragment-size) 'r) ps))
                                   ; (format t "~A~%" ps)
                                   (loop :for (start-x start-y start-z) :in ps :do
                                         (clrhash ds)
                                         (clrhash ds-flat)
                                         (loop :for (sx1 sy1 sz1) :being :the :hash-keys :of (fourth (assoc (aref (cadr cur) start-x start-y) rs))
                                               :as pos := (list start-x start-y start-z sx1 sy1)
                                               :when (eq sz1 start-z) :do
                                               ; (format t "~A~%" pos)
                                               (heap-insert q (cons pos 0))
                                               (setf (gethash pos ds) 0))
                                         (loop :until (heap-empty-p q) :do
                                               (destructuring-bind ((x y z lx ly) . dd) (heap-top q)
                                                 (heap-remove-top q)
                                                 (when (= (gethash (list x y z lx ly) ds) dd)
                                                   ; (format t "~D ~D ~D ~D ~D~%" x y z lx ly)
                                                   (setf (gethash (list x y z) ds-flat) dd)
                                                   (let ((neighbors))
                                                     (loop :for ((nx ny nz) . nd) :in (gethash (list lx ly z) (fourth (assoc (aref (cadr cur) x y) rs))) :do
                                                           (push (list x y nz nx ny nd) neighbors))
                                                     (let* ((o (position z u))
                                                            (xo (nth o x-off)) (yo (nth o y-off))
                                                            (nx (+ x xo)) (ny (+ y yo))
                                                            (qx (mod (+ lx xo) fragment-size))
                                                            (qy (mod (+ ly yo) fragment-size))
                                                            (nz (nth o opposite)))
                                                       (when (and (< -1 nx fragment-size)
                                                                  (< -1 ny fragment-size))
                                                         (push (list nx ny nz qx qy 1) neighbors)))
                                                     (loop :for (nx ny nz qx qy d) :in neighbors :do
                                                           (let ((np (list nx ny nz qx qy)))
                                                             (when (or (not (gethash np ds))
                                                                       (< (+ d dd) (gethash np ds)))
                                                               (setf (gethash np ds) (+ d dd))
                                                               (heap-insert q (cons np (+ d dd))))))))))
                                         (loop :for (ex ey ez) :in ps
                                               :as d := (gethash (list ex ey ez) ds-flat)
                                               :when d :do
                                               ; (format t "~A ~A~%" (list start-x start-y start-z) (cons (list ex ey ez) d))
                                               (push (cons (list ex ey ez) d) (gethash (list start-x start-y start-z) r))))
                                   r))
                             rs) :do
          (setf (fourth i) j)))
  (let ((td (fourth (assoc #\T rs)))
        (ans most-positive-fixnum))
    (maphash #'(lambda (k v)
                 (when (eq 'l (third k))
                   (loop :for ((x y w) . dist) :in v :when (eq 'r w) :do
                         (setf ans (min ans dist))))) td)
    (format t "~D~%" ans)))
