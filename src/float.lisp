(in-package #:json-protocol)

;;; Float output (#106): one exact shortest-digits algorithm and one layout
;;; function for both styles. No printer or reader call: the digits never
;;; depend on an implementation's float printing.

(defun float-special (x)
  "NIL for a finite float X, else :NAN, :INFINITY or :-INFINITY. JSON has
no text for the last three: backends signal JSON-ENCODE-ERROR for them."
  (flet ((nan-p (x)
           #+sbcl (sb-ext:float-nan-p x)
           #+ecl (ext:float-nan-p x)
           #-(or sbcl ecl) (/= x x))
         (infinity-p (x)
           ;; A comparison never overflows; (= x (* 2 x)) does on the
           ;; largest finite floats where float traps are enabled.
           (> (abs x) most-positive-long-float)))
    (cond ((nan-p x) :nan)
          ((infinity-p x) (if (plusp x) :infinity :-infinity)))))

(defun %shortest-digits (x &key (min-digits 2) (closest (not (typep x 'single-float))))
  "DIGITS (no leading or trailing zeros) and POINT, X = 0.DIGITS * 10^POINT,
for positive finite X: the fewest digits, at least MIN-DIGITS, that read back
as X. When two such candidates exist, CLOSEST true takes the closer one (ties
to even), NIL the lower one. The defaults give jzon's Schubfach output (2
digits at least, a single takes the lower one), checked on random floats of
both formats; Python's repr is :MIN-DIGITS 1 :CLOSEST T. Exact, in integers
and rationals."
  (multiple-value-bind (f e) (integer-decode-float x)
    (let* ((single (typep x 'single-float))
           (precision (float-digits x))
           (min-exponent (if single -149 -1074))
           (v (* f (expt 2 e)))
           (up (/ (expt 2 e) 2))
           ;; Below a power of two the gap to the next lower float is half as wide.
           (down (if (and (= f (expt 2 (1- precision))) (> e min-exponent)) (/ up 2) up))
           (low (- v down))
           (high (+ v up))
           (inclusive (evenp f))
           (point (let ((k (floor (log (float x 1d0) 10d0))))
                    (loop while (>= v (expt 10 (1+ k))) do (incf k))
                    (loop while (< v (expt 10 k)) do (decf k))
                    (1+ k))))
      (flet ((inside-p (c) (if inclusive (<= low c high) (< low c high))))
        (loop for length from min-digits
              do (let* ((scale (expt 10 (- point length)))
                        (lower (floor v scale))
                        (upper (1+ lower))
                        (lower-p (inside-p (* lower scale)))
                        (upper-p (inside-p (* upper scale))))
                   (when (or lower-p upper-p)
                     (let* ((c (cond ((and lower-p upper-p closest)
                                      (let ((dl (- v (* lower scale))) (du (- (* upper scale) v)))
                                        (cond ((< dl du) lower)
                                              ((> dl du) upper)
                                              ((evenp lower) lower)
                                              (t upper))))
                                     (lower-p lower)
                                     (t upper)))
                            (s (format nil "~D" c))
                            (end (1+ (position #\0 s :test-not #'char= :from-end t))))
                       (return (values (subseq s 0 end)
                                       (if (> (length s) length) (1+ point) point)))))))))))

(defun %write-float-digits (digits point stream &key fixed-low fixed-high exponent-style)
  "Write 0.DIGITS * 10^POINT to STREAM: fixed notation, always with a
fraction, when FIXED-LOW <= POINT <= FIXED-HIGH, else d[.ddd]e followed by
the exponent. EXPONENT-STYLE :JZON writes d.0 for one digit and e-5 / e22;
:PYTHON writes d alone and e-05 / e+22."
  (let ((n (length digits)))
    (cond ((not (<= fixed-low point fixed-high))
           (write-char (char digits 0) stream)
           (cond ((> n 1)
                  (write-char #\. stream)
                  (write-string digits stream :start 1))
                 ((eq exponent-style :jzon) (write-string ".0" stream)))
           (let ((e (1- point)))
             (ecase exponent-style
               (:jzon (format stream "e~D" e))
               (:python (format stream "e~:[+~;-~]~2,'0D" (minusp e) (abs e))))))
          ((<= point 0)
           (write-string "0." stream)
           (loop repeat (- point) do (write-char #\0 stream))
           (write-string digits stream))
          ((< point n)
           (write-string digits stream :end point)
           (write-char #\. stream)
           (write-string digits stream :start point))
          (t
           (write-string digits stream)
           (loop repeat (- point n) do (write-char #\0 stream))
           (write-string ".0" stream)))))
