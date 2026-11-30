;;; KI-317: compile FORMAT.B.9 many times, as DO-ENTRY does, with the heap
;;; moved between compiles.  Count the distinct code the compiler makes and
;;; the runs that fail.  More than one variant means the compiler output
;;; depends on where objects are; a failing run names the bad variant.

(load (merge-pathnames "../load.lisp" *load-truename*))
(load-tests :ccl nil :stress nil)

(defun ki317-strip-addresses (s)
  ;; An address in the disassembly (#x...) differs from compile to compile.
  (with-output-to-string (out)
    (let ((i 0) (n (length s)))
      (loop while (< i n)
            do (if (and (< (1+ i) n) (char= (char s i) #\#) (char= (char s (1+ i)) #\x))
                   (progn (write-string "#x?" out)
                          (incf i 2)
                          (loop while (and (< i n) (digit-char-p (char s i) 16)) do (incf i)))
                   (progn (write-char (char s i) out) (incf i)))))))

(let* ((entry (funcall (find-symbol "GET-ENTRY" "RT") (find-symbol "FORMAT.B.9" "CL-TEST")))
       (form (funcall (find-symbol "FORM" "RT") entry))
       (opt (symbol-value (find-symbol "*OPTIMIZATION-SETTINGS*" "RT")))
       (variants (make-hash-table :test 'equal))
       (junk (make-array 64 :initial-element nil))
       (fails 0)
       (n 300))
  (dotimes (k n)
    ;; Move the heap: keep some garbage of a random size alive.
    (setf (svref junk (random 64)) (make-list (random 4000)))
    (when (zerop (mod k 50)) (ccl:gc))
    (let* ((fn (let ((ccl::*suppress-compiler-warnings* t))
                 (compile nil `(lambda () (declare (optimize ,@opt)) ,form))))
           (dis (ki317-strip-addresses
                 (with-output-to-string (*standard-output*) (disassemble fn))))
           (vals (multiple-value-list (funcall fn))))
      (push k (gethash dis variants))
      (unless (equal vals '(nil))
        (incf fails)
        (when (= fails 1)
          (format t "~&KI317 FAIL at compile ~d: ~d bad cases~%" k (length (first vals)))))))
  (let ((i 0))
    (maphash (lambda (dis ks)
               (format t "~&KI317 variant ~d: ~d compile(s), ~d chars, first at ~d~%"
                       (incf i) (length ks) (length dis) (car (last ks))))
             variants))
  (format t "~&KI317 RESULT variants=~d fails=~d of ~d~%"
          (hash-table-count variants) fails n)
  (finish-output)
  (ccl:quit (if (or (> fails 0) (> (hash-table-count variants) 1)) 1 0)))
