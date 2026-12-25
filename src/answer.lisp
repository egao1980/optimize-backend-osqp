(in-package #:optimize-backend-osqp)

;;; From what one OSQP run left to the numbers of an answer. Nothing here
;;; touches OSQP. An outcome is a plist read from a handle before it closes:
;;; :status and :polish (OSQP's keywords), :x and :y (the point and its
;;; multipliers) or :certificate (vectors of doubles), :prim-res, :dual-res,
;;; :duality-gap and :rel-kkt-error (doubles), :residual (the largest of the
;;; first three in absolute value, as a rational, or NIL when one is not
;;; finite) and :accepted-p (true when ACCEPT-ANSWER took it unconverged).
;;; Every double becomes (rational x): nothing is rounded, only exact zeros
;;; are left out.

(defparameter *verdicts*
  '((:solved :solved t)
    (:solved-inaccurate :solved nil)
    (:max-iter-reached :solved nil)
    (:time-limit-reached :solved nil)
    (:primal-infeasible :primal-infeasible t)
    (:primal-infeasible-inaccurate :primal-infeasible nil)
    (:dual-infeasible :dual-infeasible t)
    (:dual-infeasible-inaccurate :dual-infeasible nil))
  "Per OSQP status that carries an answer: the verdict it stands for, and
whether OSQP met its tolerances. A limit leaves the last iterate, which
stands for a solution.")

(defun status-verdict (status)
  "Two values for the OSQP status STATUS: the verdict it stands for (:solved,
:primal-infeasible or :dual-infeasible) and whether it is converged. NIL and
NIL for a status that carries no answer."
  (let ((entry (assoc status *verdicts*)))
    (values (second entry) (third entry))))

(defun answer-values (model x)
  "The point X, one double per column of MODEL, as an alist by variable."
  (loop for name across (model-names model)
        for value across x
        collect (cons name (rational value))))

(defun row-entries (model numbers)
  "NUMBERS, one rational per row of MODEL, as an alist by the protocol's row
ids, zeros left out: a negative number belongs to the lower side of its row
and a positive one to the upper side."
  (loop for number in numbers
        for lower-id across (model-lower-ids model)
        for upper-id across (model-upper-ids model)
        unless (zerop number)
          collect (cons (if (minusp number) lower-id upper-id) number)))

(defun answer-duals (model y)
  "OSQP's multipliers Y, one double per row of MODEL, as the protocol's
duals: the rate of change of the optimal objective, in the problem's own
sense, per unit of right-hand side. For a minimised objective that is -y;
a maximised one went to OSQP negated, so it is y."
  (let ((maximize-p (model-maximize-p model)))
    (loop for (id . number) in (row-entries model (map 'list #'rational y))
          collect (cons id (if maximize-p number (- number))))))

(defun scaled-to-one (numbers)
  "The rationals NUMBERS divided by the largest of their absolute values, so
that the largest is exactly 1. NIL when all are zero."
  (let ((largest (reduce #'max numbers :key #'abs :initial-value 0)))
    (unless (zerop largest)
      (mapcar (lambda (number) (/ number largest)) numbers))))

(defun answer-multipliers (model certificate)
  "OSQP's certificate of primal infeasibility, one double per row of MODEL,
as Farkas multipliers by row id: divided by its largest absolute entry; it
has the protocol's sign as it is. NIL for a certificate of zeros."
  (let ((scaled (scaled-to-one (map 'list #'rational certificate))))
    (and scaled (row-entries model scaled))))

(defun answer-ray (model certificate)
  "OSQP's certificate of dual infeasibility, one double per column of MODEL,
as a ray by variable: divided by its largest absolute entry; it improves the
objective in the problem's own sense as it is. NIL for a certificate of
zeros."
  (let ((scaled (scaled-to-one (map 'list #'rational certificate))))
    (and scaled
         (loop for name across (model-names model)
               for number in scaled
               unless (zerop number)
                 collect (cons name number)))))

;;; The accuracy an answer states, relative to max(1, |number|). It is a
;;; statement about what OSQP was asked for and what it measured, not a
;;; proof.

(defun tolerance (settings name)
  "The tolerance NAME of the settings in effect, as a rational: the number
the caller or the backend gave, not the double OSQP holds."
  (rational (getf settings name)))

(defun stated-accuracy (accuracy settings status outcomes)
  "The accuracy an answer of STATUS (:optimal, :infeasible or :unbounded)
states, a rational: ACCURACY is the backend's, SETTINGS those in effect and
OUTCOMES the runs the answer rests on.

Converged, an optimum states the larger of the backend's accuracy and a
hundred times the looser of :eps-abs and :eps-rel (the backend's own are a
hundredth of its accuracy, so that is the accuracy itself unless the caller
loosened them); an infeasible answer states :eps-prim-inf and an unbounded
one the larger of :eps-prim-inf and :eps-dual-inf. An outcome accepted
unconverged raises that to a hundred times the largest of OSQP's primal
residual, dual residual and duality gap, when that is larger. NIL when such
a measurement is not finite: there is nothing to state."
  (let ((stated (ecase status
                  (:optimal (max accuracy
                                 (* 100 (max (tolerance settings :eps-abs)
                                             (tolerance settings :eps-rel)))))
                  (:infeasible (tolerance settings :eps-prim-inf))
                  (:unbounded (max (tolerance settings :eps-prim-inf)
                                   (tolerance settings :eps-dual-inf))))))
    (dolist (outcome outcomes stated)
      (when (getf outcome :accepted-p)
        (let ((residual (getf outcome :residual)))
          (unless residual
            (return nil))
          (setf stated (max stated (* 100 residual))))))))

(defun statistics-plist (iterations runs outcome accuracy)
  "The statistics of a solve: ITERATIONS in RUNS runs of OSQP, the status,
the polish status and the measurements of OUTCOME, the last run (NIL when
OSQP was not run), and the ACCURACY the answer states."
  (list :iterations iterations
        :runs runs
        :status (getf outcome :status :unsolved)
        :polish (getf outcome :polish :not-performed)
        :prim-res (getf outcome :prim-res)
        :dual-res (getf outcome :dual-res)
        :duality-gap (getf outcome :duality-gap)
        :rel-kkt-error (getf outcome :rel-kkt-error)
        :accuracy accuracy))
