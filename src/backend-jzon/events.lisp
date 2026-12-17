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
          :documentation "Arrays/objects open, counted across both read APIs (#34).")))

(defun %parser-error (parser e)
  "Signal the json-protocol condition for jzon condition E read by PARSER."
  (%protocol-error e :max-string-length (%max-string-length parser)
                     :max-depth (%max-depth parser)))

(defun %event-depth-error (parser)
  (let ((limit (%max-depth parser)))
    (error 'json-parse-limit-error
           :limit :max-depth :value limit
           :message (format nil "max-depth ~d exceeded" limit))))

(defun %event-source (source)
  "Normalize SOURCE for jzon:make-parser. Text in memory (a string or UTF-8
octets) is scanned first for over-long numbers and huge exponents (#51);
a stream or pathname is not."
  (flet ((scan (text)
           (check-source-limits text :max-number-length *json-max-number-length*)))
    (etypecase source
      (stream source)
      (pathname source)
      (string (scan source))
      ((vector (unsigned-byte 8))
       (scan (handler-case (encoding-protocol:decode source :encoding :utf-8)
               (error (e) (%protocol-error e))))))))

(defmethod serdes-protocol:backend-make-event-parser
    ((backend json-serdes-backend) source
     &key max-depth max-string-length)
  "NIL limits fall back to the json-protocol specials (NIL: none). jzon's own
defaults (1 MiB strings, depth 128) are never used (#25)."
  (declare (ignore backend))
  (let* ((max-depth (or max-depth *json-max-depth*))
         (max-string-length (or max-string-length *json-max-string-length*))
         (in (%event-source source))
         (parser (com.inuoe.jzon:make-parser
                  in :max-string-length (%jzon-max-string-length max-string-length))))
    (make-instance 'json-event-parser
                   :backend (serdes-protocol:find-backend :json)
                   :source source
                   :jzon parser
                   :max-depth max-depth
                   :max-string-length max-string-length)))

;; jzon's token reader takes no depth limit: count containers here.
(defmethod serdes-protocol:parse-next-event ((parser json-event-parser))
  (multiple-value-bind (event value)
      (handler-case (com.inuoe.jzon:parse-next (%jzon-parser parser))
        (com.inuoe.jzon:json-error (e) (%parser-error parser e)))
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

(defun %container-p (element)
  (or (hash-table-p element)
      (and (vectorp element) (not (stringp element)))))

;; jzon counts an element's depth from 0: give it what the open containers
;; leave. jzon needs a limit >= 1, so with no room left only a scalar passes.
(defmethod serdes-protocol:parse-next-element ((parser json-event-parser) &key)
  (let* ((limit (%max-depth parser))
         (room (and limit (- limit (%depth parser))))
         (element
           (handler-case
               (com.inuoe.jzon:parse-next-element (%jzon-parser parser)
                                                  :max-depth (and room (max room 1))
                                                  :eof-error-p nil
                                                  :eof-value :eof)
             (com.inuoe.jzon:json-parse-limit-error (e)
               (if (and room (eq :max-depth (%limit-kind e)))
                   (%event-depth-error parser)
                   (%parser-error parser e)))
             (com.inuoe.jzon:json-error (e) (%parser-error parser e)))))
    (cond ((eq element :eof)
           ;; Inside a container, :eof means jzon read its closing bracket.
           (when (plusp (%depth parser))
             (decf (%depth parser))))
          ((and room (< room 1) (%container-p element))
           (%event-depth-error parser)))
    (%from-jzon element)))

;; jzon closes the file it opened for a pathname; a caller's stream stays open.
(defmethod serdes-protocol:close-event-parser ((parser json-event-parser))
  (com.inuoe.jzon:close-parser (%jzon-parser parser))
  (call-next-method))
