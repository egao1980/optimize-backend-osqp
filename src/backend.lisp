(in-package #:optimize-backend-osqp)

;;; The backend object. It holds the accuracy, the caller's settings and the
;;; statistics of the last solve, nothing native: every OSQP handle lives
;;; inside one BACKEND-SOLVE.

(defclass osqp-backend ()
  ((accuracy :initarg :accuracy
             :initform 1d-6
             :reader osqp-backend-accuracy
             :documentation "The accuracy the backend aims for and, when OSQP delivers it, states: a
positive real that as a rational is at most 1/1000, kept as given.")
   (settings :initarg :settings
             :initform nil
             :reader osqp-backend-settings
             :documentation "A plist of cl-stack-osqp settings laid over the backend's own choices,
kept as given.")
   (statistics :initform nil
               :reader osqp-backend-statistics
               :documentation "NIL before the first solve, then a plist for the last one: :iterations
(all OSQP runs), :runs, :status and :polish (OSQP's keywords of the last
run), :prim-res, :dual-res, :duality-gap, :rel-kkt-error (its doubles, NIL
when OSQP was not run) and :accuracy (what the answer states)."))
  (:documentation "An optimize-protocol backend for linear and convex quadratic problems on
OSQP. OSQP computes in doubles: every number of an answer is the double OSQP
gave, as the rational it is, no answer is marked exact, and every answer
states an accuracy. :ACCURACY (default 1d-6) is a positive real of at most
1/1000; :SETTINGS is a plist of cl-stack-osqp settings over the backend's
own."))

(setf (documentation 'osqp-backend-accuracy 'function)
      "The accuracy BACKEND was made with, as given."
      (documentation 'osqp-backend-settings 'function)
      "The plist of cl-stack-osqp settings BACKEND was made with, as given."
      (documentation 'osqp-backend-statistics 'function)
      "The statistics of the last solve on BACKEND, a plist, or NIL before the
first: :iterations, :runs, :status, :polish, :prim-res, :dual-res,
:duality-gap, :rel-kkt-error and :accuracy.")

(defmethod initialize-instance :after ((backend osqp-backend) &key)
  (let ((accuracy (slot-value backend 'accuracy)))
    ;; the range first, so that RATIONAL never meets an infinity
    (unless (and (realp accuracy)
                 (< 0 accuracy 1)
                 (<= (rational accuracy) 1/1000))
      (error 'type-error :datum accuracy :expected-type '(real (0) 1/1000)))))

(defmethod backend-capabilities ((backend osqp-backend))
  '(:linear :quadratic :duals))

;;; The OSQP settings of a solve: the backend's own, chosen from its
;;; accuracy, with the caller's laid over them.

(defun backend-accuracy (backend)
  "The accuracy of BACKEND as a rational."
  (rational (osqp-backend-accuracy backend)))

(defun own-settings (accuracy)
  "The backend's own OSQP settings for ACCURACY, a rational. The tolerances
are a hundredth of the accuracy: with tolerances equal to it an answer OSQP
could not polish was up to three times the accuracy away. The step size
adapts by the KKT error: OSQP's default, by iterations, does not converge
on some small linear problems."
  (list :polishing t
        :polish-refine-iter 10
        :eps-abs (/ accuracy 100)
        :eps-rel (/ accuracy 100)
        :eps-prim-inf accuracy
        :eps-dual-inf accuracy
        :max-iter 100000
        :check-termination 25
        :adaptive-rho :kkt-error))

(defun plist-has-p (plist key)
  "True when PLIST names KEY, whatever its value."
  (loop for (name) on plist by #'cddr
          thereis (eq name key)))

(defun effective-settings (backend)
  "The settings in effect for a solve on BACKEND: the caller's, as given,
then each of the backend's own that the caller does not name. No key is
there twice on the backend's account, and a name OSQP does not know stays
for the binding to refuse."
  (let ((given (osqp-backend-settings backend)))
    (append given
            (loop for (name value) on (own-settings (backend-accuracy backend))
                    by #'cddr
                  unless (plist-has-p given name)
                    append (list name value)))))
