(in-package #:vutils)

(defmacro cat (&rest strings)
  "A macro expansion time concatenation of all STRINGS (which must actually be
string literals.) Often used to book keepfor long FORMAT fmt strings for
readability."
  (unless (every 'stringp strings)
    (error "CAT may only used to concatenate actual string literals at macro expansion time.~%One or more of the items in this list is not a string:~%~S."
           strings))
  (apply 'concatenate 'string strings))

(defmacro define-printer ((object stream &key (type t) (identity t)) &body body)
  "Define a PRINT-OBJECT method for `OBJECT`."
  `(defmethod print-object ((,object ,object) ,stream)
     (print-unreadable-object (,object ,stream :type ,type :identity ,identity)
       ,@body)))

(defmacro when-slot-boundp (inst slotname &body body)
  "If SLOTNAME is boundp in the INST, then execute the BODY and return the
value of the last form in BODY. Otherwise, return NIL."
  `(when (slot-boundp ,inst ',slotname)
     ,@body))

(defmacro when-found ((var lookup) &body body)
  "If `LOOKUP` is successful, perform `BODY` with `VAR` bound to the result.
`LOOKUP` is an expression that returns two values, with the second value
indicating if the lookup was successful, such as with GETHASH."
  (alexandria:with-gensyms (found)
    `(multiple-value-bind (,var ,found) ,lookup
       (declare (ignorable ,var))
       (when ,found
         ,@body))))

(defmacro unless-found ((var lookup) &body body)
  "If `LOOKUP` is unsuccessful, perform `BODY` with `VAR` bound to the result.
`LOOKUP` is an expression that returns two values, with the second value
indicating if the lookup was successful, such as with GETHASH."
  (alexandria:with-gensyms (found)
    `(multiple-value-bind (,var ,found) ,lookup
       (declare (ignorable ,var))
       (unless ,found
         ,@body))))

(defmacro if-found ((var lookup) &body (then else))
  "Depending if `LOOKUP` is successful or not, perform `THEN` or `ELSE` with
`VAR` bound to the result. `LOOKUP` is an expression that returns two values,
with the second value indicating if the lookup was successful, such as with
GETHASH."
  (alexandria:with-gensyms (found result)
    `(multiple-value-bind (,result ,found) ,lookup
       (let ((,var ,result))
         (declare (ignorable ,var))
         (if ,found ,then ,else)))))

(defmacro fn-> (function args values)
  "Declaim the `FTYPE` of function from `ARGS` to `VALUES`."
  `(declaim (ftype (function ,args ,values) ,function)))

(defmacro while (predicate &body body)
  "Loop while `PREDICATE` is satisfied."
  `(loop :while ,predicate
         :do (progn ,@body)))

(defmacro until (predicate &body body)
  "Loop until `PREDICATE` is satisfied."
  `(loop :until ,predicate
         :do ,@body))

(defmacro default (val default-val)
  "If VAL is not nil, return VAL, otherwise, return DEFAULT-VAL"
  (once-only (val)
    `(if ,val ,val ,default-val)))

(defmacro mvlet* ((&rest bindings) &body body)
  (destructuring-bind (&optional car . cdr) bindings
    (typecase car
      (null
       `(locally ,@body))
      (list
       (case (length car)
         (0 (error "Missing variable in binding list."))
         ((1 2) `(let (,car) (mvlet* ,cdr ,@body)))
         (t `(multiple-value-bind ,(butlast car) ,(car (last car))
               (declare (ignorable ,@(butlast car)))
               (mvlet* ,cdr ,@body)))))
      (symbol
       `(let (,car)
          (declare (ignorable ,car))
          (mvlet* ,cdr ,@body))))))

(defmacro mvlet ((&rest bindings) &body body)
  (labels ((process-list-binding (table binding)
             (loop :for symbol :in (butlast binding)
                   :collect (setf (href table symbol)
                                  (gensym (symbol-name symbol)))
                     :into new-symbols
                   :finally (return (append new-symbols (last binding)))))
           (process-symbol-binding (table binding)
             (setf (href table binding) (gensym (symbol-name binding))))
           (transform-bindings (bindings)
             (loop :with table = (dict)
                   :for binding :in bindings
                   :collect (typecase binding
                              (list (process-list-binding table binding))
                              (symbol (process-symbol-binding table binding)))
                     :into new-bindings
                   :finally (return (values new-bindings table)))))
    (multiple-value-bind (bindings mapping) (transform-bindings bindings)
      (let (new-bindings)
        `(mvlet* (,@bindings)
           (let (,@(progn
                     (maphash
                      (lambda (k v)
                        (push (list k v) new-bindings))
                      mapping)
                     (nreverse new-bindings)))
             (declare (ignorable ,@(hash-keys mapping)))
             ,@body))))))

(defmacro once-when-dirty-p (place-form &body body)
  "Check the boolean value at PLACE-FORM and if nil, execute the
body. When the BODY fully completes, setf PLACE-FORM to the boolean
value T. Return the value of the last expression in the body."
  (alexandria:with-gensyms (val)
    `(unless ,place-form
       ;; if the body escapes before the final setf, it _may_ be still
       ;; dirty!
       (let ((,val (progn ,@body)))
         (setf ,place-form t)
         ,val))))

(defmacro once-when-dirty-val (place-form &body body)
  "Check the value at PLACE-FORM and if nil, execute the
body. When the BODY fully completes, setf PLACE-FORM to the value of the
last form in BODY. Return the value of the last expression in the body."
  (alexandria:with-gensyms (val)
    `(unless ,place-form
       ;; if the body escapes before the final setf, it _may_ be still
       ;; dirty!
       (let ((,val (progn ,@body)))
         (setf ,place-form ,val)))))

(defmacro with-temp-package (&body body)
  (with-gensyms (package package-name)
    `(let ((,package (or (find-package ',package-name)
                         (make-package ',package-name))))
       (unwind-protect
            (let ((*package* ,package))
              ,@body)
         (delete-package ,package)))))

(defmacro mvb ((&rest vars) value-form &body body)
  "A shorter way to write the symbol MULTIPLE-VALUE-BIND."
  `(multiple-value-bind ,vars ,value-form ,@body))

(defmacro define-package (package &body options)
  (let ((extension-keywords '(:inherit :inherit-external)))
    `(defpackage ,package
       ,@(remove-if (lambda (x) (member x extension-keywords)) options :key #'car)
       ,@(mappend
          (lambda (x)
            (destructuring-bind (package . symbols) (rest x)
              `((:shadowing-import-from ,package ,@symbols)
                (:export ,@symbols))))
          (remove :inherit options :key #'car :test (complement #'eq)))
       ,@(mappend
          (lambda (x)
            (destructuring-bind (package) (rest x)
              (let ((symbols (collect-external-symbols
                              package
                              :key (lambda (x) (make-symbol (symbol-name x))))))
                `((:shadowing-import-from ,package ,@symbols)
                  (:export ,@symbols)))))
          (remove :inherit-external options :key #'car :test (complement #'eq))))))
