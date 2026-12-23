(in-package #:json-backend-jzon)

;;;; Event / pull parser via jzon (serdes-protocol GFs).

(defclass json-event-parser (serdes-protocol:serdes-event-parser)
  ((jzon :initarg :jzon :reader %jzon-parser)
   (max-depth :initarg :max-depth :initform nil :reader %max-depth
              :documentation "Protocol depth limit, or NIL: none.")
   (max-string-length :initarg :max-string-length :initform nil
                      :reader %max-string-length
                      :documentation "Protocol string limit, or NIL: none.")
   (depth :initform 0 :accessor %depth
          :documentation "Arrays/objects open, counted across both read APIs (#34).")
   (owned-stream :initarg :owned-stream :initform nil :reader %owned-stream
                 :documentation "The file opened for a pathname source, closed with the parser (#55).")))

(defun %event-depth-error (parser)
  (let ((limit (%max-depth parser)))
    (error 'json-parse-limit-error
           :limit :max-depth :value limit
           :message (format nil "max-depth ~d exceeded" limit))))

(defun %event-source (source)
  "SOURCE for jzon:make-parser, and the stream opened for it (or NIL). Text
in memory (a string or UTF-8 octets) is scanned first for over-long numbers
and huge exponents (#51); a stream, or the file of a pathname, is read
through MAKE-SOURCE-LIMITS-STREAM, which checks the same as jzon reads (#55)."
  (flet ((scan (text)
           (check-source-limits text :max-number-length *json-max-number-length*))
         (checked (stream)
           (make-source-limits-stream stream
                                      :max-number-length *json-max-number-length*)))
    (etypecase source
      (stream (values (checked source) nil))
      (pathname
       ;; Opened as jzon opens it.
       (let ((file (open source :direction :input :external-format :utf-8
                                :element-type 'character)))
         (values (checked file) file)))
      (string (values (scan source) nil))
      ((vector (unsigned-byte 8))
       (values (scan (source-text source))
               nil)))))

(defmethod serdes-protocol:backend-make-event-parser
    ((backend json-serdes-backend) source
     &key max-depth max-string-length)
  "NIL limits fall back to the json-protocol specials (NIL: none). jzon's own
defaults (1 MiB strings, depth 128) are never used (#25)."
  (declare (ignore backend))
  (let ((max-depth (or max-depth *json-max-depth*))
        (max-string-length (or max-string-length *json-max-string-length*)))
    (multiple-value-bind (in owned) (%event-source source)
      (let ((done nil))
        (unwind-protect
             (prog1 (make-instance
                     'json-event-parser
                     :backend (serdes-protocol:find-backend :json)
                     :source source
                     :jzon (com.inuoe.jzon:make-parser
                            in :max-string-length (%jzon-max-string-length max-string-length))
                     :max-depth max-depth
                     :max-string-length max-string-length
                     :owned-stream owned)
               (setf done t))
          (when (and owned (not done))
            (close owned)))))))

;; jzon's token reader takes no depth limit: count containers here.
(defmethod serdes-protocol:parse-next-event ((parser json-event-parser))
  (multiple-value-bind (event value)
      (%with-jzon-errors (:limit (values :max-string-length (%max-string-length parser)))
        ;; jzon's token reader counts no depth: a jzon limit is a string limit.
        (com.inuoe.jzon:parse-next (%jzon-parser parser)))
    (case event
      ((:begin-array :begin-object)
       (let ((limit (%max-depth parser)))
         (when (and limit (>= (%depth parser) limit))
           (%event-depth-error parser)))
       (incf (%depth parser)))
      ((:end-array :end-object)
       (decf (%depth parser))))
    (case event
      ((nil) (values nil nil))
      (:value (values :value (%from-jzon value)))
      (:object-key (values :object-key value))
      (otherwise (values event value)))))

(defmethod serdes-protocol:parse-next-element ((parser json-event-parser) &key)
  "The next value, built from PARSE-NEXT-EVENT: depth and limits are counted
once, for both read APIs (#34). :EOF at the end of input, or when the read
ends the open container."
  ;; STACK: open containers, innermost first, as (:array . reversed elements)
  ;; or (object . pending name).
  (let ((stack nil))
    (loop
      (multiple-value-bind (event value) (serdes-protocol:parse-next-event parser)
        (flet ((add (v)
                 (let ((top (first stack)))
                   (cond ((null top) (return v))
                         ((eq (car top) :array) (push v (cdr top)))
                         (t (setf (gethash (cdr top) (car top)) v))))))
          (ecase event
            ((nil) (return :eof))
            (:value (add value))
            (:begin-array (push (cons :array nil) stack))
            (:begin-object (push (cons (make-hash-table :test #'equal) nil) stack))
            (:object-key
             (unless stack
               (error 'json-parse-error :message "no JSON value at an object name"))
             (setf (cdr (first stack)) value))
            ((:end-array :end-object)
             (let ((top (pop stack)))
               (cond ((null top) (return :eof))
                     ((eq (car top) :array) (add (coerce (nreverse (cdr top)) 'vector)))
                     (t (add (car top))))))))))))

;; jzon closes the file it opened for a pathname; a caller's stream stays open.
(defmethod serdes-protocol:close-event-parser ((parser json-event-parser))
  (com.inuoe.jzon:close-parser (%jzon-parser parser))
  (when (%owned-stream parser)
    (close (%owned-stream parser)))
  (call-next-method))
