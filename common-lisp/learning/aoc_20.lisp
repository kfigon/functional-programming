(defun d1p1 (data) 
    (let ((set (make-hash-table :test #'equal)))
        (dolist (x data) (setf (gethash x set) t)) 
        (dolist (x data)
            (let ((to-find (- 2020 x)))
                (when (gethash to-find set)
                    (return-from d1p1 (* to-find x)))))))

(defun read-file (path)
    (with-open-file (in path)
        (loop for line = (read-line in nil)
            while line
            collect line)))

(defun parse-p1 (data) (mapcar #'parse-integer data))

(defstruct pass-entry
    min max char pass)
; 1-3 a: abcde
; 1-3 b: cdefg
; 2-9 c: ccccccccc
(defun parse-password (line)
    (let* ((dash (position #\- line))
           (space (position #\Space line))
           (colon (position #\: line))
           (min (parse-integer line :end dash))
           (max (parse-integer line :start (+ 1 dash) :end space))
           (character (char line (+ 1 space)))
           (pass (string-trim " " (subseq line (+ 1 colon)))))
        (make-pass-entry :min min :max max :char character :pass pass)))

(defun parse-d2-p1 (data) (mapcar #'parse-password data))

(defun valid-pass-p (pass) 
    (let ((occurence (count (pass-entry-char pass) (pass-entry-pass pass))))
        (and (>= occurence (pass-entry-min pass))
             (<= occurence (pass-entry-max pass)))))

(defun d2p1 (data) (count-if #'valid-pass-p data))


(print (d1p1 (parse-p1 (read-file "resources/aoc_d1_20.txt"))))
(print (d2p1 (parse-d2-p1 (read-file "resources/aoc_d2_20.txt"))))

(defun coord (x y data) (char (nth y data) x))
(defun sizes (data) (values (length (first data)) (length data)))

(defun is-tree-p (c) (eql #\# c))

(defun d3-p1-traverse (right down data)
    (multiple-value-bind (x-size y-size) (sizes data)
    (loop 
        for y from 0 below y-size by down
        for x from 0 by right
        for x-wrapped = (mod x x-size)
        count (is-tree-p (coord x-wrapped y data)))))

(defun d3-p2-trav (data)
  (let* ((pairs (list '(1 1) '(3 1) '(5 1) '(7 1) '(1 2)))
        (vals (loop for pair in pairs collect (d3-p1-traverse (first pair) (second pair) data))))
    (reduce #'* vals :initial-value 1)))

(let ((data (read-file "resources/aoc_d3_20.txt")))
    (format t "~%d3p1: ~a~%" (d3-p1-traverse 3 1 data))
    (format t "d3p2: ~a~%" (d3-p2-trav data))); 736527114


(defun init-str-hash () (make-hash-table :test #'equal))
(defparameter *required-fields* (init-str-hash))

(defun set-prop (key)
    (setf (gethash key *required-fields*) t))

(defun has-prop-p (key)
    (multiple-value-bind (v ok) (gethash key *required-fields*)
        ok))

(loop for k in '("byr" "iyr" "eyr" "hgt" "hcl" "ecl" "pid" "cid")
    do (set-prop k))

(defun init-vec () (make-array 0 :adjustable t :fill-pointer 0))
; parse with reduce, (acc, line). Acc can be a list! (group, out)
; (defun parse-d4 (data)
;     (let ((vals init-str-hash)
;           (out (init-vec)))
;         out))

; '("foo" "bar" "" "asdf" "asd" "" "xax")
(defun acc-fn (acc v)
    (let ((pending (first acc))
          (out (second acc)))
        (if (equal "" v)
            (progn 
                (push pending out)
                (setf pending nil))
            (push v pending))   
    (setf (first acc) pending
          (second acc) out)
    acc))
; I want (("foo" "bar") ("asdf" "asd") ("xax"))
(reduce #'acc-fn '("foo" "bar" "" "asdf" "asd" "" "xax") :initial-value '(nil nil))

; better
(loop with result = nil
      with current = nil
      for v in '("foo" "bar" "" "asdf" "asd" "" "xax")
      do (if (equal v "")
             (progn
               (push current result)
               (setf current nil))
             (push v current))
      finally (when current (push current result))
              (return result))