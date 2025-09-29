;;;;

(defpackage :signatures
  (:export #:defsignature #:defimpl)
  (:use :cl :alexandria :serapeum)
  (:import-from :trivia #:match)
  (:import-from :mgl-pax #:defsection #:macro)
  #+sb-package-locks
  (:lock t)
  #+asdf
  (:documentation #.(asdf:system-description (asdf:find-system "signatures"))))

(in-package :signatures)



(defsection @signatures (:title "***Signatures***")
  ("signatures" asdf:system)

  "Signatures provides forms for specifying the signature of a Lisp function, it's type, docstring, arguments and default values independently from it's implementation, much like an Ada package specification or a C header file. This is useful for \"glue\" libraries that provide a single interface to the user, but load different concrete implementations depending on the environment they're built under."

  "```cl-transcript
(defsignature greet-user (&key (who \"world\"))
  (:documentation \"Print a greeting to WHO.\"))
=> (GREET-USER)

(defimpl greet-user (&key who (greeting \"Hello, \") (enthusiastically t))
  (format t \"~a~a~:[~;!~]~%\" greeting who enthusiastically))
=> GREET-USER

(documentation 'greet-user 'function)
=> \"Print a greeting to WHO.\"

(greet-user)
.. Hello, world!
..
=> NIL
(greet-user :greeting \"おはよう\" :who \"世界\" :enthusiastically nil)
.. おはよう世界
..
=> NIL
```"

  (defsignature macro)
  (defimpl macro))



(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *props* '()))

(defmacro defprop (name)
  `(progn
     (pushnew ',name *props*)
     (defplace ,name (function &optional default)
       (get function ',name default))))

(defprop has-signature-p)
(defprop signature-lambda-list)
(defprop signature-ftype)
(defprop signature-docstring)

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

(define-condition unrecognized-option (error function-name-mixin)
  ((clause :initarg :clause :reader option-clause))
  (:report (lambda (self stream)
             (format stream "~a: unrecognized clause: ~s"
                     (function-name self) (option-clause self)))))

(defun derive-ftype (lambda-list)
  (multiple-value-bind (required optional rest keyword aok? aux key?) (parse-ordinary-lambda-list lambda-list)
    (declare (ignore aux))
    `(function
      ,(unparse-ordinary-lambda-list
        (mapcar (constantly t) required)
        (mapcar (constantly t) optional)
        (not (null rest))
        (mapcar (lambda (key) (list (caar key) t)) keyword)
        aok? nil key?)
      t)))

(defun process-option (function clause)
  (match clause
    ((list :documentation docstring) (setf (signature-docstring function) docstring))
    ((list :ftype ftype) (setf (signature-ftype function) ftype))
    (_ (error 'unrecognized-option :function function :clause clause))))

(defmacro defsignature (name (&rest lambda-list) &body options)
  "Declare (but do not define) NAME as a function with LAMBDA-LIST. OPTIONS is a list of clauses of one of the following forms:
- `(:DOCUMENTATION docstring)`: Specifies a default docstring for implementations of NAME, if none is provided by the corresponding DEFIMPL.
- `(:FTYPE ftype)`: declaims NAME to be of FTYPE. If omitted, a generic FTYPE is derived from LAMBDA-LIST."
  (setf (has-signature-p name) t
        (signature-lambda-list name) lambda-list)
  (when (member '&aux lambda-list)
    (warn 'ignored-&aux-in-signature :function name))
  (mapc (partial #'process-option name) options)
  `(progn
     ,@(loop for prop in *props* collect `(setf (,prop ',name) ',(funcall prop name)))
     (declaim (ftype ,(ensure (signature-ftype name) (derive-ftype lambda-list)) ,name))))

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
      (append (mapcar #'augment s-optional i-optional)
              (slice i-optional (length s-optional))))

    (defun augment-keyword (s-keyword i-keyword)
      (append (mapcar (lambda (s-key)
                        (augment s-key (assoc (caar s-key) i-keyword :key #'car)))
                      (intersection s-keyword i-keyword :key #'caar))
              (set-difference i-keyword s-keyword :key #'caar)))

    (multiple-value-bind (s-required s-optional s-rest s-keyword s-aok? s-aux s-key?)
        (parse-ordinary-lambda-list (signature-lambda-list function))
      (declare (ignore s-aux))
      (multiple-value-bind (i-required i-optional i-rest i-keyword i-aok? i-aux i-key?)
          (parse-ordinary-lambda-list lambda-list)

        (assert-agreement-on "whether keyword parameters are taken" (null s-key?) (null i-key?))
        (when s-aok? ; an implementation may allow for keyword parameters other than the signature
          (assert-agreement-on "whether other keyword arguments are allowed" (null s-aok?) (null i-aok?)))
        (when s-rest ; an implementation may take more optional parameters than its signature
          (assert-agreement-on "whether a &rest parameter is taken" (null s-rest) (null i-rest)))
        (assert-agreement-on "the amount of required parameters taken" (length s-required) (length i-required))
        (assert-agreement-on "the amount of optional parameters taken" (length s-optional) (length i-optional) #'>=)
        (let ((s-keys (mapcar #'caar s-keyword))
              (i-keys (mapcar #'caar i-keyword)))
          (assert-agreement-on "whether a common subset of keyword parameters are taken" s-keys i-keys #'subsetp))

        (unparse-ordinary-lambda-list
         i-required
         (augment-optional s-optional i-optional)
         i-rest
         (augment-keyword s-keyword i-keyword)
         i-aok? i-aux i-key?)))))

(defun split-docstring (body)
  (if (stringp (car body))
      (values (car body) (cdr body))
      (values nil body)))

(defmacro defimpl (name (&rest lambda-list) &body body)
  "Define an implementation for NAME, which must have had it's signature previously declared by DEFSIGNATURE. LAMBDA-LIST should be congruent to the signature's declared lambda-list; that is, the amount of required and optional parameters accepted should be the same between both; the set of keyword parameters accepted by the implementation should be a superset of the ones declared by the signature; and both should agree on their acceptance of &REST, &KEY and &ALLOW-OTHER-KEYS. NIL defaults for &OPTIONAL and &KEY parameters are replaced by the DEFSIGNATURE's corresponding default, if applicable. If BODY does not contain a docstring, the docstring provided in the :DOCUMENTATION clause of the corresponding DEFSIGNATURE is used."
  (cond ((not (has-signature-p name))
         (warn "Defining an implementation for function ~a without a corresponding sigature." name)
         `(defun ,name ,lambda-list
            ,@body))
        (t (multiple-value-bind (docstring body) (split-docstring body)
             `(defun ,name ,(augment-lambda-list name lambda-list)
                ,(or docstring (signature-docstring name))
                ,@body)))))



#+nil
(pax:update-asdf-system-readmes @signatures "signatures")
