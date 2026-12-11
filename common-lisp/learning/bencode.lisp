; strings and those are encoded with the string length followed by a 
; colon and the string itself length:string, 
; e.g yes will be encoded into 3:yes
;
; ints those are encoded between i, e letters, 
; e.g 59 will be encoded into i59e
;
; lists can contain any of the bencode types 
; and it's encoded with l, e, e.g list of 1, 2 
; numbers is encoded into li1ei2e or with spaces 
; for verbosity l i1e i2e e
; dicts are mapping from strings to any type and encoded 
; between letters d, e, e.g name => hi and num => 3 
; is encoded into d4:name2:hi3:numi3ee or with spaces 
; for verbosity d 4:name 2:hi 3:num i3e e

(defun encode-int (num)
    (format nil "i~ae" num))

(defun encode-str (str)
    (format nil "~a:~a" (length str) str))

(defun process-hash-map (m)
    (loop for k being the hash-key in m using (hash-value v) collect (format nil "~a~a" (encode-str k) (encode v))))

(defun encode (val)
    (typecase val
        (integer (encode-int val))
        (string (encode-str val))
        (list (format nil "l~{~a~}e" (mapcar #'encode val)))
        (hash-table (format nil "d~{~a~}e" (process-hash-map val)))
        (t (error "invalid type ~a: ~a" (type-of val) val))))


(defun chop-left-right (str) (subseq str 1 (- (length str) 1)))

(defun read-until (seq pred) 
  "read until predicate, return chars with numbers and rest"
    (loop for i below (length seq)
        while (funcall pred (char seq i))
        finally (return (values (subseq seq 0 i) (subseq seq i (length seq))))))

(defun decode-int (str))

(let ((m (make-hash-table :test #'equal))
     (expected "d4:name2:hi3:numi3e4:listl3:foo3:bari123eee"))
   (setf (gethash "name" m) "hi") 
   (setf (gethash "num" m) 3)
   (setf (gethash "list" m) '("foo" "bar" 123))
   (assert (equal expected (encode m))))

