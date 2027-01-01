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

(defparameter *powers-of-ten*
  (coerce (loop for k from 0 to 22 collect (expt 10 k)) 'simple-vector)
  "10^0 … 10^22 as integers.")

(defun %power-of-ten (k)
  (svref *powers-of-ten* k))

(defun %integer-digits (c length)
  "The decimal digits of C > 0, which has LENGTH of them, without trailing zeros."
  (loop
    (multiple-value-bind (q r) (floor c 10)
      (unless (zerop r) (return))
      (setf c q)
      (decf length)))
  (let ((digits (make-string length)))
    (loop for i from (1- length) downto 0
          do (multiple-value-bind (q r) (floor c 10)
               (setf (char digits i) (digit-char r)
                     c q)))
    digits))

(defun %digits-in-interval (v exact low high most point min-digits closest)
  "DIGITS and POINT for %SHORTEST-DIGITS. V is the float cut to MOST + 1
digits, EXACT true if nothing was cut; the integers LOW to HIGH on that scale
read back as the float, and a multiple of 10 or more always lies there."
  (flet ((unit (length) (%power-of-ten (- (1+ most) length))))
    ;; A length that works makes every greater one work: bisect.
    (let ((length min-digits) (enough most))
      (loop while (< length enough)
            do (let* ((middle (floor (+ length enough) 2))
                      (unit (unit middle))
                      (lower (- v (mod v unit))))
                 (if (or (<= low lower) (<= (+ lower unit) high))
                     (setf enough middle)
                     (setf length (1+ middle)))))
      (let ((unit (unit length)))
        (multiple-value-bind (lower rest) (floor v unit)
          (let* ((lower-p (<= low (- v rest)))
                 (upper-p (<= (+ (- v rest) unit) high))
                 (twice (* 2 rest))
                 (c (if (and lower-p
                             (or (not upper-p)
                                 (not closest)
                                 (< twice unit)
                                 (and (= twice unit) exact (evenp lower))))
                        lower
                        (1+ lower))))
            (if (= c (%power-of-ten length))
                (values "1" (1+ point))
                (values (%integer-digits c length) point))))))))

(defun %shortest-digits (x &key (min-digits 2) (closest (not (typep x 'single-float))))
  "DIGITS (no leading or trailing zeros) and POINT, X = 0.DIGITS * 10^POINT,
for positive finite X: the fewest digits, at least MIN-DIGITS, that read back
as X. When two such candidates exist, CLOSEST true takes the closer one (ties
to even), NIL the lower one. The defaults give jzon's Schubfach output (2
digits at least, a single takes the lower one), checked on random floats of
both formats; Python's repr is :MIN-DIGITS 1 :CLOSEST T. Exact, in integers:
X and the ends of its rounding interval are scaled once, so that X has one
digit more than a float of its format ever needs; the rest is fixnum work."
  (multiple-value-bind (f e) (integer-decode-float x)
    (let* ((precision (float-digits x))
           (most (+ 2 (floor (* precision 30103) 100000))) ; 9 for a single, 17 for a double
           (min-exponent (if (typep x 'single-float) -149 -1074))
           (inclusive (evenp f))
           (point (1+ (floor (log (float x 1d0) 10d0)))))
      (loop
        ;; In units of 2^(E-2), X is 4F and half the gap to the next float 2.
        ;; K units are K * M / (D * 2^-SHIFT) units of 10^(POINT-MOST-1).
        (let* ((n (- (1+ most) point))
               (binary (+ e -2 n))
               (m (ash (if (plusp n) (expt 5 n) 1) (max binary 0)))
               (d (if (minusp n) (expt 5 (- n)) 1))
               (shift (min binary 0)))
          (flet ((scaled (k)
                   ;; The floor, and true if it is exact.
                   (let ((p (* k m)))
                     (if (= d 1)
                         (values (ash p shift) (not (ldb-test (byte (- shift) 0) p)))
                         (multiple-value-bind (q r) (floor p (ash d (- shift)))
                           (values q (zerop r)))))))
            (multiple-value-bind (v exact) (scaled (* 4 f))
              ;; The logarithm can be one off next to a power of ten.
              (cond ((>= v (%power-of-ten (1+ most))) (incf point))
                    ((< v (%power-of-ten most)) (decf point))
                    (t
                     (return
                      (%digits-in-interval
                       v exact
                       ;; Below a power of two the gap to the next lower
                       ;; float is half as wide.
                       (multiple-value-bind (q exact)
                           (scaled (- (* 4 f)
                                      (if (and (= f (ash 1 (1- precision))) (> e min-exponent)) 1 2)))
                         (if (and inclusive exact) q (1+ q)))
                       (multiple-value-bind (q exact) (scaled (+ (* 4 f) 2))
                         (if (and exact (not inclusive)) (1- q) q))
                       most point min-digits closest)))))))))))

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
