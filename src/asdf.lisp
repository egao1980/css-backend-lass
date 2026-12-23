;;;; ASDF component :LASS-STYLESHEET.
;;;;
;;;;   (defsystem "engels"
;;;;     :defsystem-depends-on ("css-backend-lass")
;;;;     :components ((:lass-stylesheet "engels" :output "../css/engels.css"
;;;;                                             :pretty nil)))
;;;;
;;;; The source is NAME.lass. COMPILE-OP compiles it with COMPILE-LASS-FILE
;;;; (includes relative to it) and writes (WRITE-STYLESHEET sheet :pretty P)
;;;; to the output: UTF-8, LF newlines on every OS, no extra trailing newline,
;;;; superseding an existing file, creating missing directories. :PRETTY
;;;; defaults to NIL (minified, like LASS:GENERATE). :OUTPUT is merged with
;;;; the component's pathname typed "css" (as LASS's LASS-FILE); without it
;;;; the output is NAME.css next to the source. LOAD-OP does nothing.
;;;;
;;;; As LASS does for LASS-FILE, the class is also defined in ASDF/INTERFACE so
;;;; the keyword :LASS-STYLESHEET resolves when this system is only in
;;;; :DEFSYSTEM-DEPENDS-ON.

;;;;
;;;; COMPILE-OP records every file read through :INCLUDE in a sidecar next to
;;;; the output (NAME.lass-includes). ASDF takes those files as additional inputs,
;;;; so editing an included file rebuilds the CSS; an output without its sidecar
;;;; is stale and compiled again.

(in-package #:css-backend-lass)

(defun %includes-file (output)
  "The sidecar listing OUTPUT's last compile's :INCLUDE files."
  (make-pathname :type "lass-includes" :defaults output))

(defun %read-included-files (output)
  "Return the include names and a second value true for a valid record, even NIL."
  (handler-case
      (with-open-file (in (%includes-file output) :external-format :utf-8)
        (with-standard-io-syntax
            (let* ((*read-eval* nil)
                   (names (read in)))
              (when (and (listp names) (list-length names)
                         (every #'stringp names)
                         (eq in (read in nil in)))
                (values names t)))))
    (error () nil)))

(defun %write-included-files (output names)
  (with-open-file (out (%includes-file output) :direction :output
                                               :if-exists :supersede
                                               :if-does-not-exist :create
                                               :external-format :utf-8)
    (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil))
          (prin1 names out)
          (terpri out)))))

(defclass lass-stylesheet (asdf:source-file)
  ((output :initarg :output :initform nil :reader lass-stylesheet-output)
   (pretty :initarg :pretty :initform nil :reader lass-stylesheet-pretty))
  (:default-initargs :type "lass")
  (:documentation "ASDF component: compile a LASS file to a .css file through
the css-protocol model at COMPILE-OP."))

(defclass asdf/interface::lass-stylesheet (lass-stylesheet) ())

(defmethod asdf:source-file-type ((c lass-stylesheet) (s asdf:module)) "lass")

(defmethod asdf:output-files ((op asdf:compile-op) (c lass-stylesheet))
  (values
   (list (merge-pathnames
          (or (lass-stylesheet-output c)
              (pathname-name (asdf:component-pathname c)))
          (make-pathname :type "css" :defaults (asdf:component-pathname c))))
   t))

(defmethod asdf:additional-input-files ((op asdf:compile-op) (c lass-stylesheet))
  "The files the last compile read through :INCLUDE."
  (let ((output (first (asdf:output-files op c))))
    (when output
      (loop for name in (%read-included-files output)
            collect (uiop:parse-native-namestring name)))))

(defmethod asdf:operation-done-p ((op asdf:compile-op) (c lass-stylesheet))
  "A missing or unreadable include record makes the stylesheet stale."
  (let ((output (first (asdf:output-files op c))))
    (and output (nth-value 1 (%read-included-files output)))))

(defmethod asdf:perform ((op asdf:load-op) (c lass-stylesheet))
  t)

(defmethod asdf:perform ((op asdf:compile-op) (c lass-stylesheet))
  (let* ((output (first (asdf:output-files op c)))
         (*include-files-recording* t)
         (*included-files* '())
         (text (css-protocol:write-stylesheet
                (compile-lass-file (asdf:component-pathname c))
                :pretty (lass-stylesheet-pretty c)))
         ;; #\Newline is LF in every Lisp string; writing octets keeps it LF
         ;; (no OS newline translation) and the encoding UTF-8.
         (octets (encoding-protocol:encode text :encoding :utf-8)))
    (ensure-directories-exist output)
    (with-open-file (out output :direction :output
                                :element-type '(unsigned-byte 8)
                                :if-exists :supersede
                                :if-does-not-exist :create)
      (write-sequence octets out))
    (%write-included-files output *included-files*)
    output))
