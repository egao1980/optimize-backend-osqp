(in-package #:optimize-backend-osqp)

;;; BACKEND-SOLVE: the OSQP runs that decide a problem, the restarts of a run
;;; that stopped short, the budget. This is the only file that touches
;;; cl-stack-osqp; a handle lives inside one RUN of ATTEMPT.

(defun finite-double-p (number)
  "True when the double NUMBER is neither an infinity nor a NaN."
  (osqp:without-float-traps
    (and (= number number)
         (<= (abs number) most-positive-double-float))))

(defun read-outcome (handle status polish)
  "What the run of HANDLE that ended with STATUS and the polish status POLISH
left, as an outcome: only what OSQP has in that status is asked for."
  (let ((verdict (status-verdict status))
        (prim-res (osqp:info handle :prim-res))
        (dual-res (osqp:info handle :dual-res))
        (duality-gap (osqp:info handle :duality-gap)))
    (append
     (list :status status :polish polish)
     (ecase verdict
       (:solved
        (multiple-value-bind (x y) (osqp:solution handle)
          (list :x x :y y)))
       (:primal-infeasible
        (list :certificate (osqp:primal-infeasibility-certificate handle)))
       (:dual-infeasible
        (list :certificate (osqp:dual-infeasibility-certificate handle)))
       ((nil) '()))
     (list :prim-res prim-res
           :dual-res dual-res
           :duality-gap duality-gap
           :rel-kkt-error (osqp:info handle :rel-kkt-error)
           :residual (and (every #'finite-double-p
                                 (list prim-res dual-res duality-gap))
                          (max (abs (rational prim-res))
                               (abs (rational dual-res))
                               (abs (rational duality-gap))))))))

(defun outcome-finite-p (outcome)
  "True when every number an answer would take from OUTCOME is finite."
  (and (every #'finite-double-p (getf outcome :x))
       (every #'finite-double-p (getf outcome :y))
       (every #'finite-double-p (getf outcome :certificate))))

(defun run-settings (settings limit)
  "SETTINGS with :max-iter LIMIT, or as they are when LIMIT is NIL."
  (if limit
      (list* :max-iter limit
             (loop for (name value) on settings by #'cddr
                   unless (eq name :max-iter)
                     append (list name value)))
      settings))

(defun restarts-from-zero-p (status)
  "True when OSQP keeps no iterate after a run that ended with STATUS, so that
its next run on the same handle starts from zero: the two
-infeasible-inaccurate statuses."
  (member status '(:primal-infeasible-inaccurate :dual-infeasible-inaccurate)))

(defun attempt (backend model allowance)
  "Solve MODEL from the start with at most ALLOWANCE iterations over all its
OSQP runs, or with OSQP's own limit alone when ALLOWANCE is NIL. Four
values: the answer, (status . arguments of MAKE-SOLUTION), or NIL when the
allowance ran out (a run stopped unconverged with nothing left, or a further
run was needed with nothing left); the iterations of all runs; the runs; the
outcome of the last run.

A run that stops short of its tolerances with allowance left signals
OSQP-NOT-CONVERGED inside the restarts CONTINUE and ACCEPT-ANSWER, with its
handle open. A status that is no answer, and numbers no answer can be made
of, are the error OSQP-UNDECIDED."
  (let* ((accuracy (backend-accuracy backend))
         (settings (effective-settings backend))
         ;; OSQP's own limit, the caller's or the backend's. Anything that is
         ;; not a count is left for the binding to refuse
         (limit (let ((given (getf settings :max-iter)))
                  (and (typep given '(integer 1)) given)))
         (used 0)
         (runs 0)
         (last nil)
         ;; the :max-iter of the stretch OSQP is making or has just made
         (given nil))
    (labels ((note (stated)
               (setf (slot-value backend 'statistics)
                     (statistics-plist used runs last stated)))
             (out ()
               (return-from attempt (values nil used runs last)))
             (undecided ()
               (note accuracy)
               (error 'osqp-undecided :status (getf last :status)))
             (spent-p ()
               (and allowance (>= used allowance)))
             (stretch ()
               ;; the iterations OSQP may make before it stops: its limit,
               ;; or what is left of the allowance when that is less
               (cond ((null limit) nil)
                     (allowance (min limit (- allowance used)))
                     (t limit)))
             (stated (verdict outcome first)
               ;; what an answer resting on OUTCOME, a run that ended with
               ;; VERDICT, states; FIRST is the run before it, if any
               (ecase verdict
                 (:solved (if first
                              (stated-accuracy accuracy settings :unbounded
                                               (list first outcome))
                              (stated-accuracy accuracy settings :optimal
                                               (list outcome))))
                 (:primal-infeasible
                  (stated-accuracy accuracy settings :infeasible (list outcome)))
                 (:dual-infeasible
                  (stated-accuracy accuracy settings :unbounded (list outcome)))))
             (usable (outcome)
               (unless (outcome-finite-p outcome)
                 (undecided))
               outcome)
             (run (objective-p first)
               ;; one handle: the objective, or the same rows with a zero
               ;; objective. Returns an outcome that stands as an answer
               (when (spent-p)
                 (out))
               (incf runs)
               (destructuring-bind (&optional p-start p-index p-value)
                   (and objective-p (model-p model))
                 (destructuring-bind (&optional a-start a-index a-value)
                     (model-a model)
                   (osqp:with-osqp (handle :q (if objective-p
                                                  (model-q model)
                                                  (model-zero-q model))
                                           :l (model-lower model)
                                           :u (model-upper model)
                                           :p-start p-start
                                           :p-index p-index
                                           :p-value p-value
                                           :a-start a-start
                                           :a-index a-index
                                           :a-value a-value
                                           :settings (run-settings settings (setf given (stretch))))
                     (loop
                       (multiple-value-bind (status polish) (osqp:solve handle)
                         (incf used (osqp:iterations handle))
                         (setf last (read-outcome handle status polish))
                         (multiple-value-bind (verdict converged-p)
                             (status-verdict status)
                           (cond ((null verdict)
                                  (undecided))
                                 (converged-p
                                  (return (usable last)))
                                 ;; stopped short with nothing left: the
                                 ;; budget came first, whatever the status
                                 ((spent-p)
                                  (out))
                                 (t
                                  (note (stated verdict
                                                (list* :accepted-p t last)
                                                first))
                                  (restart-case
                                      (error 'osqp-not-converged
                                             :status status
                                             :statistics (osqp-backend-statistics backend))
                                    (continue ()
                                      :report "Run OSQP on: from where it stopped with the same limit again, or, after an -infeasible-inaccurate status, from the start with a longer limit."
                                      ;; after an -infeasible-inaccurate status OSQP keeps no
                                      ;; iterate: its next run starts from zero, and with the
                                      ;; same limit it would end where this one did. So that
                                      ;; run gets one limit more than the one that just ended
                                      (let ((more (if (and limit (restarts-from-zero-p status))
                                                      (let ((longer (+ given limit)))
                                                        (if allowance
                                                            (min longer (- allowance used))
                                                            longer))
                                                      (stretch))))
                                        (when more
                                          (setf given more)
                                          (osqp:update-settings handle :max-iter more))))
                                    (accept-answer ()
                                      :report "Take OSQP's verdict as it stands."
                                      (setf last (list* :accepted-p t last))
                                      (return (usable last)))))))))))))
             (answer (status outcomes &rest arguments)
               (let ((stated (stated-accuracy accuracy settings status outcomes)))
                 (unless stated
                   (undecided))
                 (return-from attempt
                   (values (list* status :accuracy stated arguments)
                           used runs last))))
             (infeasible (outcome)
               ;; a certificate of zeros proves nothing
               (answer :infeasible (list outcome)
                       :multipliers (or (answer-multipliers
                                         model (getf outcome :certificate))
                                        (undecided)))))
      (let ((first (run t nil)))
        (ecase (status-verdict (getf first :status))
          (:solved
           (answer :optimal (list first)
                   :values (answer-values model (getf first :x))
                   :duals (answer-duals model (getf first :y))))
          (:primal-infeasible
           (infeasible first))
          (:dual-infeasible
           ;; a direction of unbounded descent, not yet a feasible point:
           ;; the same rows with a zero objective say which
           (let ((second (run nil first)))
             (ecase (status-verdict (getf second :status))
               (:solved
                (answer :unbounded (list first second)
                        :values (answer-values model (getf second :x))
                        :ray (or (answer-ray model (getf first :certificate))
                                 (undecided))))
               (:primal-infeasible
                (infeasible second))
               (:dual-infeasible
                (undecided))))))))))

(defmethod backend-solve ((backend osqp-backend) problem &key budget)
  (let* ((model (problem-model problem))
         (early (model-answer model))
         (accuracy (backend-accuracy backend))
         ;; the budget, plus every number given to STORE-VALUE
         (allowance budget))
    (loop
      (multiple-value-bind (answer iterations runs outcome)
          (cond ((eql allowance 0) (values nil 0 0 nil))
                (early (values (list* (first early) :accuracy accuracy (rest early))
                               0 0 nil))
                ;; every attempt starts from the model, so the iterations
                ;; are the problem's, however the steps were allowed
                (t (attempt backend model allowance)))
        ;; the iterations, plus one closing step
        (let ((answered-p (and answer
                               (or (null allowance)
                                   (>= allowance (1+ iterations))))))
          (setf (slot-value backend 'statistics)
                (statistics-plist iterations runs outcome
                                  (if answered-p
                                      (getf (rest answer) :accuracy)
                                      accuracy)))
          (when answered-p
            (return (apply #'make-solution problem (first answer)
                           :exact-p nil (rest answer)))))
        ;; no handle is open here: a handler may leave non-locally
        (let ((more (signal-budget-exceeded budget)))
          (if more
              (incf allowance more)
              (return (make-solution problem :budget
                                             :exact-p nil :accuracy accuracy))))))))
