(defparameter list-a '(4 6 3 5 2 3 14 5 3 6 7 3))
(defparameter list-b '(1 5 87 5 908 5 798))
(defparameter h-tab (make-hash-table))
(setf (gethash 'foo h-tab) 2)
(setf (gethash 'bar h-tab) 123)
(setf (gethash 'baz h-tab) 734)

(defun pp (f) (format t "~A~%" f))

(loop :for i :in list-a :do (print i))
(format t "~%")

(pp (loop :for i :in list-a
      :for j :in list-b
      :collect (+ i j)))

(pp (loop :for c :across "foobar" :collect c))

(pp (loop :for i :in list-a 
            :when (evenp i)
            :collect i))

(pp (loop :for i :in list-a 
            :when (evenp i)
            :do (print i)
            :collect i))

(pp (loop :for i :in list-a
            :while (evenp i)
            :collect i))

(pp (loop :for k :being :the :hash-keys :in h-tab :using (hash-value v)
          :collect (cons k v)))
          

; init and subsequent fetcher
(pp (loop :for v = 15 :then (+ v 5)
          :for i :in list-a
          :collect (+ v i)))

(pp (loop :with biggest-so-far = 0
           :for i :in list-a
           :when (> i biggest-so-far) :do (setf biggest-so-far i)
           :finally (return biggest-so-far))) 

(pp (loop for i in list-a maximize i))

(pp (loop for i in list-a :when (= i 7) :return i))

(pp (loop for i in list-a 
        when (evenp i) collect i into evens
        when (oddp i)  collect i into odds
        finally (return (list evens odds))))

(pp (loop for (a b) in `((1 2) (3 2) (4 5)) collect (+ a b)))

