(in-package #:optimize-backend-osqp)

;;; From a problem to the data OSQP takes: minimise 1/2 x'Px + q'x on
;;; l <= Ax <= u. Columns are the variables in declaration order; rows are
;;; the constraint rows that have terms, in order, then one row per variable
;;; that has a bound. Everything is computed in rationals and turned into
;;; the nearest doubles at the end.

(defclass model ()
  ((names :initarg :names :reader model-names
          :documentation "The variable names, a simple vector in declaration order.")
   (maximize-p :initarg :maximize-p :reader model-maximize-p
               :documentation "True when the objective was given to OSQP negated.")
   (q :initarg :q :reader model-q
      :documentation "The linear coefficients, one double per column.")
   (zero-q :initarg :zero-q :reader model-zero-q
           :documentation "As many zeros: the objective of the feasibility run.")
   (p :initarg :p :reader model-p
      :documentation "The upper triangle of the Hessian by columns, a list of the starts, the
row indices and the values, or NIL for a linear objective.")
   (a :initarg :a :reader model-a
      :documentation "The rows by columns, as P, or NIL for a problem with no rows.")
   (lower :initarg :lower :reader model-lower
          :documentation "The lower side of each row, a double or NIL.")
   (upper :initarg :upper :reader model-upper
          :documentation "The upper side of each row, a double or NIL.")
   (lower-ids :initarg :lower-ids :reader model-lower-ids
              :documentation "Per row, the id of the protocol's row a negative multiplier belongs to.")
   (upper-ids :initarg :upper-ids :reader model-upper-ids
              :documentation "Per row, the id of the protocol's row a positive multiplier belongs to.")
   (answer :initarg :answer :reader model-answer
           :documentation "The answer when OSQP is not needed, (status . arguments of
MAKE-SOLUTION), or NIL."))
  (:documentation "A problem as OSQP's columns and rows, and its answer when OSQP is not
needed."))

(defparameter *no-bound* (expt 10 30)
  "A bound of this size or more is no bound to OSQP.")

(defun lower-side (bound)
  "BOUND as a lower side: NIL when there is none or it is no bound to OSQP."
  (and bound (> bound (- *no-bound*)) bound))

(defun upper-side (bound)
  "BOUND as an upper side: NIL when there is none or it is no bound to OSQP."
  (and bound (< bound *no-bound*) bound))

(defun double (number)
  "The double nearest to NUMBER, or NIL for NIL."
  (and number (coerce number 'double-float)))

(defun doubles (numbers)
  "The sequence NUMBERS as a vector of the nearest doubles, NIL entries kept."
  (map 'simple-vector #'double numbers))

(defun constant-row-holds-p (relation rhs)
  "True when the row 0 RELATION RHS holds."
  (ecase relation
    (<= (<= 0 rhs))
    (>= (>= 0 rhs))
    (= (zerop rhs))))

(defun false-row-multiplier (relation rhs)
  "The Farkas multiplier that makes the false row 0 RELATION RHS read 0 < 0."
  (ecase relation
    (<= 1)
    (>= -1)
    (= (if (plusp rhs) -1 1))))

(defun answer-without-osqp (false-row variables)
  "The answer of a problem that needs no solver, or NIL: a false constant row
(FALSE-ROW, an entry (id . multiplier)), then the first variable whose lower
bound is above its upper bound, then a problem with no variables."
  (cond (false-row
         (list :infeasible :multipliers (list false-row)))
        ((loop for variable in variables
               for name = (variable-name variable)
               for low = (variable-lower variable)
               for high = (variable-upper variable)
               when (and low high (> low high))
                 return (list :infeasible
                              :multipliers (list (cons (list :lower name) -1)
                                                 (cons (list :upper name) 1)))))
        ((null variables)
         (list :optimal :values '() :duals '()))))

(defun compressed-columns (columns)
  "COLUMNS, a vector of lists of (row . value) in ascending row order, in
compressed-column form: a list of the starts (one more than the columns),
the row indices and the values as doubles. NIL when there is no entry."
  (let ((count (reduce #'+ columns :key #'length)))
    (when (plusp count)
      (let ((starts (make-array (1+ (length columns))))
            (indices (make-array count))
            (values (make-array count))
            (position 0))
        (loop for column across columns
              for j from 0
              do (setf (svref starts j) position)
                 (loop for (row . value) in column
                       do (setf (svref indices position) row
                                (svref values position) (double value))
                          (incf position)))
        (setf (svref starts (length columns)) position)
        (list starts indices values)))))

(defun hessian-columns (quadratic index n sign)
  "The upper triangle of the Hessian of the terms QUADRATIC, (((x . y) .
coefficient) ...), times SIGN, as a vector of N columns of (row . value) in
ascending row order: 2c on the diagonal for c x^2, c at (min, max) for
c x y, one entry per position, zeros left out."
  (let ((columns (make-array n :initial-element '())))
    (loop for ((x . y) . coefficient) in quadratic
          for i = (gethash x index)
          for j = (gethash y index)
          for row = (min i j)
          for column = (max i j)
          for value = (* sign (if (= i j) (* 2 coefficient) coefficient))
          for entry = (assoc row (svref columns column))
          do (if entry
                 (incf (cdr entry) value)
                 (push (cons row value) (svref columns column))))
    (map-into columns
              (lambda (column)
                (sort (remove 0 column :key #'cdr) #'< :key #'car))
              columns)))

(defun problem-model (problem)
  "PROBLEM as a MODEL."
  (let* ((variables (problem-variables problem))
         (n (length variables))
         (names (map 'simple-vector #'variable-name variables))
         (index (make-hash-table :test 'eq :size (max 16 n)))
         (columns (make-array n :initial-element '()))
         (m 0)
         (lower '())
         (upper '())
         (lower-ids '())
         (upper-ids '())
         (false-row nil))
    (loop for name across names
          for j from 0
          do (setf (gethash name index) j))
    (flet ((add-row (terms low high lower-id upper-id)
             (loop for (name . coefficient) in terms
                   do (push (cons m coefficient)
                            (svref columns (gethash name index))))
             (push (lower-side low) lower)
             (push (upper-side high) upper)
             (push lower-id lower-ids)
             (push upper-id upper-ids)
             (incf m)))
      ;; the constraint rows come first in PROBLEM-ROWS, the bound rows after
      (loop for (id relation terms rhs) in (problem-rows problem)
            repeat (length (problem-constraints problem))
            do (cond (terms
                      (add-row terms
                               (and (member relation '(>= =)) rhs)
                               (and (member relation '(<= =)) rhs)
                               id id))
                     ((and (null false-row)
                           (not (constant-row-holds-p relation rhs)))
                      (setf false-row
                            (cons id (false-row-multiplier relation rhs))))))
      ;; one row per variable that has a bound OSQP sees. A multiplier goes
      ;; to the side its sign names when the row has both sides, else to the
      ;; one side it has
      (loop for variable in variables
            for name = (variable-name variable)
            for low = (lower-side (variable-lower variable))
            for high = (upper-side (variable-upper variable))
            when (or low high)
              do (add-row (list (cons name 1)) low high
                          (list (if low :lower :upper) name)
                          (list (if high :upper :lower) name))))
    (multiple-value-bind (sense linear constant quadratic)
        (problem-objective-terms problem)
      (declare (ignore constant))
      (let* ((maximize-p (eq sense :maximize))
             (sign (if maximize-p -1 1))
             (q (make-array n :initial-element 0)))
        (loop for (name . coefficient) in linear
              do (setf (svref q (gethash name index)) (* sign coefficient)))
        (make-instance
         'model
         :names names
         :maximize-p maximize-p
         :q (doubles q)
         :zero-q (make-array n :initial-element 0d0)
         :p (compressed-columns (hessian-columns quadratic index n sign))
         :a (compressed-columns (map 'simple-vector #'reverse columns))
         :lower (doubles (reverse lower))
         :upper (doubles (reverse upper))
         :lower-ids (coerce (reverse lower-ids) 'simple-vector)
         :upper-ids (coerce (reverse upper-ids) 'simple-vector)
         :answer (answer-without-osqp false-row variables))))))
