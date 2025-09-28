;;;;

(defpackage :signatures
  (:use :c2cl :alexandria :serapeum)
  (:import-from :tassels/utilities #:lambda-list-variables))

(in-package :signatures)



(defmacro defprop (name)
  `(progn
     (defun ,name (place &optional default)
       (get place ',name default))

     (defun (setf ,name) (new-value place &optional default)
       (declare (ignore default))
       (setf (get place ',name) new-value))))



(defprop has-signature-p)
(defprop signature-lambda-list)

(define-condition function-name-mixin ()
  ((function :initarg :function :reader function-name)))

(define-condition not-implemented (error function-name-mixin)
  ()
  (:report (lambda (self stream)
             (format stream "~a: not implemented." (function-name self)))))

(define-condition ignored-&aux-in-signature (style-warning function-name-mixin)
  ()
  (:report (lambda (self stream)
             (format stream "~a: &aux bindings have no effect within a signature declaration."
                     (function-name self)))))

(defun derive-ftype (lambda-list)
  (multiple-value-bind (required optional rest keyword aok? aux key?) (parse-ordinary-lambda-list lambda-list)
    (declare (ignore aux))
    `(function
      ,(unparse-ordinary-lambda-list
        (mapcar (constantly t) required)
        (mapcar (constantly t) optional)
        (not (null rest))
        (mapcar (lambda (key) (list (caaar key) t)) keyword)
        aok? nil key?)
      t)))

(defmacro defsignature (name (&rest lambda-list))
  (setf (has-signature-p name) t
        (signature-lambda-list name) lambda-list)
  (when (member '&aux lambda-list)
    (warn 'ignored-&aux-in-signature :function name))
  ;; TODO make the FTYPE user-specifiable
  `(declaim (ftype ,(derive-ftype lambda-list) ,name)))

(defun augment-lambda-list (function lambda-list)
  (local
    (defun assert-agreement-on (matter signature implementation &optional (comparison #'eql))
      (assert (funcall comparison signature implementation) ()
              "~a: signature and implementation disagree on ~a: ~a vs ~a"
              function matter signature implementation))

    (defun augment (signature implementation)
      (destructuring-bind (s-name s-optional s-provided-p) signature
        (declare (ignorable s-name s-optional s-provided-p))
        (destructuring-bind (i-name i-optional i-provided-p) implementation
          (declare (ignorable i-name i-optional i-provided-p))
          (list i-name (or i-optional s-optional) i-provided-p))))

    (defun augment-optional (s-optional i-optional)
      (mapcar #'augment s-optional i-optional))

    (defun augment-keyword (s-keyword i-keyword)
      (append (mapcar (lambda (s-key)
                        (augment s-key (assoc (caaar s-key) i-keyword :key #'caaar)))
                      s-keyword)
              (set-difference i-keyword s-keyword :key #'caaar)))

    (multiple-value-bind (s-required s-optional s-rest s-keyword s-aok? s-aux s-key?)
        (parse-ordinary-lambda-list (signature-lambda-list function))
      (declare (ignore s-aux))
      (multiple-value-bind (i-required i-optional i-rest i-keyword i-aok? i-aux i-key?)
          (parse-ordinary-lambda-list lambda-list)

        (assert-agreement-on "whether keyword parameters are taken" (null s-key?) (null i-key?))
        (assert-agreement-on "whether other keyword arguments are allowed" (null s-aok?) (null i-aok?))
        (assert-agreement-on "whether a &rest parameter is taken" (null s-rest) (null i-rest))
        (assert-agreement-on "the amount of required parameters taken" (length s-required) (length i-required))
        (assert-agreement-on "the amount of optional parameters taken" (length s-optional) (length i-optional))
        (let ((s-keys (mapcar #'caaar s-keyword))
              (i-keys (mapcar #'caaar i-keyword)))
          (assert-agreement-on "whether a common subset of keyword parameters are taken" s-keys i-keys #'subsetp))

        (unparse-ordinary-lambda-list
         i-required
         (augment-optional s-optional i-optional)
         i-rest
         (augment-keyword s-keyword i-keyword)
         i-aok? i-aux i-key?)))))

(defmacro defimpl (name (&rest lambda-list) &body body)
  (cond ((not (has-signature-p name))
         (warn "Defining an implementation for function ~a without a corresponding sigature." name)
         `(defun ,name ,lambda-list
            ,body))
        (t `(defun ,name ,(augment-lambda-list name lambda-list)
              ,@body))))
