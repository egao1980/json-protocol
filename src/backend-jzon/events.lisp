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
                 :documentation "The file opened for a pathname source, closed with the parser (#55).")
   (incomplete :initarg :incomplete :initform nil :reader %incomplete
               :documentation "Under :PARTIAL T, the JSON-SYNTAX-ERROR the source was closed at (#93).")
   (at-eof :initform nil :accessor %at-eof
           :documentation "True once PARSE-NEXT-EVENT has returned EOF.")))

(defun %event-depth-error (parser)
  (let ((limit (%max-depth parser)))
    (error 'json-parse-limit-error
           :limit :max-depth :value limit
           :message (format nil "max-depth ~d exceeded" limit))))

(defgeneric %event-source (source)
  (:documentation "SOURCE for jzon:make-parser, and the stream opened for it (or
NIL). Text in memory (a string or UTF-8 octets) is scanned first for
over-long numbers and huge exponents (#51); a stream, or the file of a
pathname, is read through MAKE-SOURCE-LIMITS-STREAM, which checks the same as
jzon reads (#55). A new source kind is a new method."))

(defun %checked-stream (stream)
  (make-source-limits-stream stream :max-number-length *json-max-number-length*))

(defmethod %event-source ((source stream))
  (values (%checked-stream source) nil))

(defmethod %event-source ((source pathname))
  ;; Opened as jzon opens it.
  (let ((file (open source :direction :input :external-format :utf-8
                           :element-type 'character)))
    (values (%checked-stream file) file)))

(defmethod %event-source ((source string))
  (values (check-source-limits source :max-number-length *json-max-number-length*) nil))

(defmethod %event-source ((source vector))
  ;; Octets (SOURCE-TEXT decodes UTF-8 and rejects other vectors).
  (%event-source (source-text source)))

(defgeneric %partial-text (source max-depth)
  (:documentation "SOURCE read whole and closed off by CLOSE-JSON-TEXT (#93):
(values TEXT INCOMPLETE). A pathname's file is read and closed here."))

(defmethod %partial-text (source max-depth)
  (close-json-text source :max-depth max-depth :backend (make-jzon-backend)))

(defmethod %partial-text ((source pathname) max-depth)
  ;; Octets, so a UTF-8 sequence cut at the end of the file is a truncation.
  (with-open-file (in source :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (close-json-text (subseq octets 0 (read-sequence octets in))
                       :max-depth max-depth :backend (make-jzon-backend)))))

(defmethod serdes-protocol:backend-make-event-parser
    ((backend json-serdes-backend) source
     &key max-depth max-string-length aliases partial)
  "BACKEND is the parser's backend. A NIL limit falls back to the json-protocol
special (*JSON-MAX-DEPTH*, *JSON-MAX-STRING-LENGTH*; NIL there: none), so an
explicit NIL here is not \"no limit\" as it is in DECODE. jzon's own defaults
(1 MiB strings, depth 128) are never used (#25). ALIASES: accepted, no effect
(JSON has no anchors). PARTIAL true: the source is read whole and closed off
as DECODE :PARTIAL T closes it; the events are those of the closed text and
EVENT-PARSER-INCOMPLETE gives the JSON-SYNTAX-ERROR after EOF (#93)."
  (declare (ignore aliases))
  (let ((max-depth (or max-depth *json-max-depth*))
        (max-string-length (or max-string-length *json-max-string-length*))
        (incomplete nil)
        (parser nil))
    (when partial
      (setf (values source incomplete) (%partial-text source max-depth)))
    (multiple-value-bind (in owned) (%event-source source)
      (unwind-protect
           (setf parser (make-instance
                         'json-event-parser
                         :backend backend
                         :source source
                         :jzon (com.inuoe.jzon:make-parser
                                in :max-string-length (%jzon-max-string-length max-string-length))
                         :max-depth max-depth
                         :max-string-length max-string-length
                         :owned-stream owned
                         :incomplete incomplete))
        (unless (or parser (null owned))
          (close owned))))))

;; jzon's token reader takes no depth limit: count containers here.
(defmethod serdes-protocol:parse-next-event ((parser json-event-parser))
  (multiple-value-bind (event value)
      (%with-jzon-errors (:limit (values :max-string-length (%max-string-length parser)))
        (com.inuoe.jzon:parse-next (%jzon-parser parser)))
    (case event
      ((:begin-array :begin-object)
       (let ((limit (%max-depth parser)))
         (when (and limit (>= (%depth parser) limit))
           (%event-depth-error parser)))
       (incf (%depth parser))
       (values event value))
      ((:end-array :end-object)
       (decf (%depth parser))
       (values event value))
      ((nil) (setf (%at-eof parser) t) (values nil nil))
      (:value (values :value (%jzon-scalar value)))
      (otherwise (values event value)))))

(defmethod serdes-protocol:event-parser-incomplete ((parser json-event-parser))
  ;; The closed condition, once EOF is reached (#93).
  (and (%at-eof parser) (%incomplete parser)))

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
  (unwind-protect (com.inuoe.jzon:close-parser (%jzon-parser parser))
    (when (%owned-stream parser)
      (close (%owned-stream parser))))
  (call-next-method))
