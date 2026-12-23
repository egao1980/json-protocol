(in-package #:json-protocol/tests)

;;;; #65: backends translate only foreign conditions, inside the dynamic
;;;; extent of the signal, and always keep the cause.

(defclass %signalling-input (trivial-gray-streams:fundamental-character-input-stream)
  ((on-first-read :initarg :on-first-read :reader %on-first-read
                  :documentation "Called with the stream before the first character.")
   (fired :initform nil :accessor %fired)
   (content :initarg :content :reader %content)
   (index :initform 0 :accessor %index))
  (:documentation "Reads CONTENT, after calling ON-FIRST-READ once."))

(defmethod trivial-gray-streams:stream-read-char ((s %signalling-input))
  (unless (%fired s)
    (setf (%fired s) t)
    (funcall (%on-first-read s) s))
  (if (< (%index s) (length (%content s)))
      (prog1 (char (%content s) (%index s)) (incf (%index s)))
      :eof))

(defmethod trivial-gray-streams:stream-unread-char ((s %signalling-input) char)
  (declare (ignore char))
  (decf (%index s))
  nil)

(defun %input (text on-first-read)
  (make-instance '%signalling-input :content text :on-first-read on-first-read))

(defun %backend (name)
  (ecase name
    (:jzon (json-backend-jzon:make-jzon-backend))
    (:yason (json-backend-yason:make-yason-backend))))

(deftest-parametrize programming-errors-pass-through
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  ;; A TYPE-ERROR below the backend is not a parse failure.
  (ok (signals (backend-decode (%backend backend)
                               (%input "[1]" (lambda (s)
                                               (declare (ignore s))
                                               (error 'type-error :datum 1 :expected-type 'string))))
               'type-error))
  (ok (not (typep (handler-case
                      (backend-decode (%backend backend)
                                      (%input "[1]" (lambda (s)
                                                      (declare (ignore s))
                                                      (error 'type-error :datum 1
                                                                         :expected-type 'string))))
                    (error (e) e))
                  'json-error))))

(deftest-parametrize restarts-survive-translation
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  ;; The source offers a restart; the caller sees JSON-PARSE-ERROR with the
  ;; stream error as its cause and can still take the restart.
  (let* ((cause nil)
         (value (handler-bind ((json-parse-error
                                 (lambda (e)
                                   (setf cause (json-error-cause e))
                                   (invoke-restart (find-restart '%retry-read)))))
                  (backend-decode (%backend backend)
                                  (%input "[1]" (lambda (s)
                                                  (restart-case (error 'stream-error :stream s)
                                                    (%retry-read () nil))))))))
    (ok (equalp #(1) value))
    (ok (typep cause 'stream-error))))

(deftest-parametrize foreign-errors-keep-their-cause
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (let ((e (%condition-of (lambda () (backend-decode (%backend backend) "[1, tru]")))))
    (ok (typep e 'json-parse-error))
    (ok (typep (json-error-cause e) 'error))
    (ok (not (typep (json-error-cause e) 'json-error))))
  (let ((e (%condition-of
            (lambda ()
              (backend-encode (%backend backend) #(1 2)
                              :stream (make-instance '%failing-output))))))
    (ok (typep e 'json-encode-error))
    (ok (typep (json-error-cause e) 'stream-error))))

(defclass %failing-output (trivial-gray-streams:fundamental-character-output-stream) ()
  (:documentation "Every write signals STREAM-ERROR."))

(defmethod trivial-gray-streams:stream-write-char ((s %failing-output) char)
  (declare (ignore char))
  (error 'stream-error :stream s))

(defmethod trivial-gray-streams:stream-write-string ((s %failing-output) string &optional start end)
  (declare (ignore string start end))
  (error 'stream-error :stream s))

(deftest-parametrize non-finite-floats-do-not-encode
    ((backend) :ids ("jzon" "yason") (:jzon) (:yason))
  (dolist (x (remove nil (mapcar #'%py-special-float '("inf" "-inf" "nan"))))
    (ok (signals (backend-encode (%backend backend) (vector x)) 'json-encode-error))
    (ok (signals (backend-encode (%backend backend) x) 'json-encode-error))))

(deftest jzon-limit-kind-is-counted
  ;; Both limits given: the kind comes from what was counted, not jzon's text.
  (let ((jzon (json-backend-jzon:make-jzon-backend)))
    (ok (eq :max-depth (%limit-kind-of
                        (lambda () (backend-decode jzon "[[[1]]]" :max-depth 2
                                                                  :max-string-length 10)))))
    (ok (eq :max-string-length (%limit-kind-of
                                (lambda () (backend-decode jzon "[\"abcdef\"]" :max-depth 5
                                                                               :max-string-length 3)))))
    (ok (eql 2 (json-limit-error-value
                (%condition-of (lambda () (backend-decode jzon "[[[1]]]" :max-depth 2
                                                                         :max-string-length 10)))))))
  (flet ((element (text &rest limits)
           (lambda ()
             (let ((p (apply #'serdes-protocol:make-event-parser text :format :json limits)))
               (serdes-protocol:parse-next-element p)))))
    (ok (eq :max-depth (%limit-kind-of (element "[[[[1]]]]" :max-depth 2 :max-string-length 3))))
    (ok (eq :max-string-length
            (%limit-kind-of (element "[\"abcdef\"]" :max-depth 5 :max-string-length 3))))))
