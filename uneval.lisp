(uiop:define-package #:uneval
    (:use #:cl)
  (:export #:uneval #:uneval-object #:*detect-circle*
           #:with-detect-circle #:define-uneval-printer))

(in-package #:uneval)

(defgeneric uneval-object (object)
  (:documentation "Does the actual work of `uneval'. Users may specialize this generic function but
may not call it directly. To uneval recursively, call `uneval' directly. User
defined methods must take care to maintain the invariant (eval (uneval X)) ~ X."))

(declaim (type hash-table *detect-circle-table*))
(defvar *detect-circle-table*)
(setf (documentation '*detect-circle-table* 'variable)
      "Hash table for detecting circularity.
Values are 0 for first-seen objects, and T for multiple-seen objects.")

(defvar *detect-circle-dry-run* nil)

(defun uneval-quote (object)
  (if (or (consp object)
          (and (symbolp object)
               (not (eq object t))
               (not (eq object nil))
               (not (keywordp object))))
      `',object
      object))

(defmethod uneval-object ((object t)) (uneval-quote object))

(defun uneval (object)
  "Returns a form that evaluates to an object similar to OBJECT."
  (when (boundp '*detect-circle-table*)
    (ecase (gethash object *detect-circle-table*)
      ((nil)
       (when *detect-circle-dry-run*
         (setf (gethash object *detect-circle-table*) 0)))
      ((0)
       (when *detect-circle-dry-run*
         (setf (gethash object *detect-circle-table*) t)
         (return-from uneval (uneval-quote object))))
      ((t) (return-from uneval (uneval-quote object)))))
  (uneval-object object))

(defmacro with-detect-circle ((object) &body body)
  "Detect shared references in OBJECT, then evaluate BODY, such that `uneval' calls
in BODY return quoted forms for shared references in OBJECT."
  `(let ((*detect-circle-table* (make-hash-table :test 'eq)))
     (let ((*detect-circle-dry-run* t))
       (uneval ,object))
     ,@body))

(defvar *detect-circle* t
  "In printers defined with `define-uneval-printer', when `*print-circle*' is true,
use `with-detect-circle' to detect shared references and print them as quoted
forms, so that CL printer preserve their sharing.")

(defmacro define-uneval-printer (specializer)
  `(defmethod print-object ((object ,specializer) stream)
     (when (and *print-readably* (not *read-eval*))
       (error 'print-not-readable :object object))
     (write-string "#." stream)
     (if (boundp '*detect-circle-table*)
         (write (uneval-object object) :stream stream)
         (if (and *detect-circle* *print-circle*)
             (with-detect-circle (object)
               (write (uneval-object object) :stream stream))
             (write (uneval object) :stream stream)))))
