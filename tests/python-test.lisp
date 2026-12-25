(in-package #:json-protocol/tests)

;;;; ENCODE :STYLE :PYTHON against json.dumps output frozen by
;;;; tools/gen-python-dumps.py (tests/python-dumps.sexp). Every case runs
;;;; on both backends and must give the same bytes.

(defun %py-special-float (name)
  "Infinity / NaN for NAME, or NIL where the implementation cannot make one
(the case is then skipped)."
  (let ((inf #+sbcl sb-ext:double-float-positive-infinity
             #+ecl (symbol-value (find-symbol "DOUBLE-FLOAT-POSITIVE-INFINITY" "EXT"))
             #-(or sbcl ecl) nil))
    (when inf
      (cond ((string= name "inf") inf)
            ((string= name "-inf") (- inf))
            ((string= name "nan")
             #+sbcl (sb-kernel:make-double-float -524288 0) ; quiet NaN
             #-sbcl (ignore-errors (- inf inf)))))))

(defun %py-build (spec)
  "Lisp value for a case VALUE in the generator's notation."
  (cond ((vectorp spec)
         (if (stringp spec) spec (map 'vector #'%py-build spec)))
        ((atom spec) spec)
        ((eq (car spec) :codes) (apply #'%text (cdr spec)))
        ((eq (car spec) :float) (%py-special-float (second spec)))
        ((eq (car spec) :hash)
         (let ((table (make-hash-table :test #'equal)))
           (loop for (k . v) in (cdr spec)
                 do (setf (gethash (%py-build k) table) (%py-build v)))
           table))
        (t (mapcar (lambda (c) (cons (%py-build (car c)) (%py-build (cdr c))))
                   spec))))

(defun %py-cases ()
  (%fixture-forms "python-dumps.sexp"))

(deftest-parametrize python-dumps-table
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    (let ((cases (%py-cases))
          (failures '()))
      (ok (> (length cases) 400))
      (loop for (id spec options expected-spec) in cases
            for value = (%py-build spec)
            for expected = (%py-build expected-spec)
            unless (and (null value) (consp spec) (eq (car spec) :float))
              do (let ((got (handler-case (apply #'encode value options)
                              (error (e) (format nil "ERROR: ~a" e)))))
                   (unless (string= expected got)
                     (push (list id expected got) failures))))
      (ok (null failures)
          (format nil "~d python cases differ~{~%  ~s~}" (length failures)
                  (subseq failures 0 (min 10 (length failures))))))))

(deftest-parametrize python-style-options
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  (with-backend (backend)
    ;; Any option selects the python style; defaults stay compact.
    (ok (string= "{\"a\":[1,2]}" (encode '(("a" 1 2)))))
    (ok (string= "{\"a\": [1, 2]}" (encode '(("a" 1 2)) :style :python)))
    (ok (string= "{\"b\": 1, \"a\": 2}" (encode '((:b . 1) (:a . 2)) :sort-keys nil)))
    (ok (string= "{\"a\": 2, \"b\": 1}" (encode '((:b . 1) (:a . 2)) :sort-keys t)))
    (ok (string= "\"é\"" (encode "é" :ensure-ascii nil)))
    (ok (string= "\"\\u00e9\"" (encode "é" :style :python)))
    ;; First duplicate wins, symbols downcase, plists are arrays.
    (ok (string= "{\"k\": 1}" (encode '(("k" . 1) (:k . 2)) :style :python)))
    (ok (string= "[\"a\", 1]" (encode (list "a" 1) :style :python)))
    (ok (string= "0.5" (encode 1/2 :style :python)))
    (ok (string= "0.1" (encode 0.1f0 :style :python)))
    (ok (string= (format nil "{~%  \"a\": 1~%}")
                 (with-output-to-string (s)
                   (encode '(("a" . 1)) :stream s :indent 2))))
    (ok (equalp (encoding-protocol:encode "[\"\\u00e9\"]")
                (encode-to-octets #("é") :style :python)))
    (ok (equalp (encoding-protocol:encode "[\"é\"]")
                (encode-to-octets #("é") :ensure-ascii nil)))))

(deftest-parametrize encode-style-choice
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; #69: an explicit :compact is compact or an error, never Python style.
  (with-backend (backend)
    (ok (string= "[1,2]" (encode #(1 2) :style :compact)))
    (ok (string= "[1, 2]" (encode #(1 2) :sort-keys nil)) "no :style + option: Python")
    (dolist (option '((:indent 2) (:item-separator ",") (:key-separator ":")
                      (:ensure-ascii nil) (:sort-keys t) (:allow-nan nil)))
      (ok (signals (apply #'encode #(1) :style :compact option) 'json-encode-error)
          (format nil ":compact with ~s" (first option)))
      (ok (signals (apply #'encode-to-octets #(1) :style :compact option) 'json-encode-error)
          (format nil "octets :compact with ~s" (first option))))
    (ok (signals (encode #(1) :style :pretty) 'type-error))
    (ok (signals (eval '(encode 1 :false-nil t)) 'program-error) ":false-nil is gone")
    ;; With STREAM both styles write and return no values.
    (dolist (options '(() (:style :compact) (:style :python) (:indent 2)))
      (let ((values :unset))
        (with-output-to-string (s)
          (setf values (multiple-value-list (apply #'encode #(1) :stream s options))))
        (ok (null values) (format nil "no values with ~s" options))))))

(deftest python-style-errors
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "a" ht) 1 (gethash :a ht) 2)
    (ok (signals (encode ht :style :python) 'json-encode-error)))
  (ok (signals (encode #c(1 2) :style :python)
               'json-encode-error))
  (ok (string= "[1, null]"
               (handler-bind ((json-encode-error
                                (lambda (c)
                                  (declare (ignore c))
                                  (use-value :null))))
                 (encode (vector 1 #c(1 2))
                         :style :python))))
  (ok (signals (encode #(1) :style :bogus) 'type-error))
  #+sbcl
  (ok (signals (encode sb-ext:double-float-positive-infinity :allow-nan nil)
               'json-encode-error)))

(deftest-parametrize python-style-float-extremes
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; json-protocol#61: the infinity check overflowed on the largest finite
  ;; floats outside SBCL and ECL.
  (with-backend (backend)
    (ok (string= "1.7976931348623157e+308"
                 (encode most-positive-double-float :style :python)))
    (ok (string= "-1.7976931348623157e+308"
                 (encode most-negative-double-float :style :python)))
    (ok (string= "[1.7976931348623157e+308]"
                 (encode (vector most-positive-double-float) :style :python)))))

(deftest python-style-float-ties
  ;; json-protocol#106: two shortest candidates equally close take the even
  ;; one, as CPython's repr does (json.dumps(-1733099691197917.25)). The
  ;; printer route rounded half up. Singles follow the same rule.
  (ok (string= "-1733099691197917.2" (encode -1733099691197917.25d0 :style :python)))
  (ok (string= "-564824581761551.2" (encode -564824581761551.25d0 :style :python)))
  (ok (string= "1444123.2" (encode 1444123.25f0 :style :python)))
  (ok (string= "5e-324" (encode 4.9406564584124654d-324 :style :python)))
  (ok (string= "4.9e-324" (encode 4.9406564584124654d-324 :style :compact))
      "compact keeps two digits"))

(deftest-parametrize encode-float-overflow
    ((backend) :ids ("jzon" "yason" "builtin") (:jzon) (:yason) (:builtin))
  ;; json-protocol#102: a ratio past the double range is a json-encode-error
  ;; in both styles, with the arithmetic error as cause.
  (with-backend (backend)
    (dolist (options '(() (:style :python) (:sort-keys t)))
      (let ((c (handler-case (apply #'encode (/ (expt 10 400) 3) options)
                 (error (e) e))))
        (ok (typep c 'json-encode-error) (format nil "json-encode-error with ~s" options))
        (ok (typep (json-error-cause c) 'arithmetic-error)
            (format nil "arithmetic cause with ~s" options))))))
