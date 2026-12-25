(in-package #:optimize-backend-osqp/tests)

;;; Fixtures: the backend under test, the exact oracles, arithmetic over
;;; problems and answers, and problems whose answers are known.
;;;
;;; The backend's names are written be:name, with one colon: a name the
;;; backend does not export is a reader error when its file is loaded.

(defvar *sink* nil
  "Where a test stores a value it only computes for its conditions, so that
the compiler cannot drop the call.")

(defparameter *staged-tolerance* 1/10000
  "How far, relative to max(1, |number|), a total, an objective or a required
row of an answer made by the protocol's stages may be from the exact QP
backend's. A staged answer states no accuracy of its own in optimize-protocol
0.4.0, and each stage is held on the doubles of the stage before, so the
tests state this tolerance.")

(defparameter *layout-tolerance* 1/100000
  "How far, relative to max(1, |number|), a width of a least-squares layout
may be from the exact optimum.")

(defparameter *statistics-keys*
  '(:iterations :runs :status :polish :prim-res :dual-res :duality-gap
    :rel-kkt-error :accuracy)
  "The keys the statistics of a solve have at least.")

(defparameter *unconverged-statuses*
  '(:solved-inaccurate :primal-infeasible-inaccurate :dual-infeasible-inaccurate
    :max-iter-reached :time-limit-reached)
  "The OSQP statuses that mean it stopped before its tolerances were met.")

(defun new-backend (&rest initargs)
  "A fresh OSQP-BACKEND."
  (apply #'make-instance 'be:osqp-backend initargs))

(defun exact-backend ()
  "The exact oracle for linear and quadratic problems: optimize-backend-qp."
  (make-instance 'qp-backend))

(defun answer (problem &rest keys)
  "PROBLEM solved by a fresh OSQP-BACKEND."
  (apply #'solve problem :backend (new-backend) keys))

(defun statistic (backend key)
  (getf (be:osqp-backend-statistics backend) key))

(defun known-statistics (backend)
  "The statistics of BACKEND under the keys of the contract, timings and
anything else left out."
  (loop for key in *statistics-keys*
        collect key
        collect (statistic backend key)))

;;; Arithmetic that needs no backend

(defun within-p (found expected accuracy)
  "True when EXPECTED lies in the interval the protocol gives FOUND at
ACCURACY: FOUND plus or minus ACCURACY times max(1, |FOUND|)."
  (<= (abs (- found expected)) (* accuracy (max 1 (abs found)))))

(defun double-p (number)
  "True when the rational NUMBER is exactly a double-float: what (rational x)
gives for a double x, and what rounding to a simpler fraction does not."
  (and (rationalp number)
       (= number (rational (coerce number 'double-float)))))

(defun row-sum (terms values)
  "The sum of TERMS, ((name . coefficient) ...), at VALUES, an alist."
  (loop for (name . coefficient) in terms
        sum (* coefficient (cdr (assoc name values)))))

(defun row-excess (relation sum rhs)
  "How far SUM is on the wrong side of RHS; 0 when the row holds."
  (ecase relation
    (<= (max 0 (- sum rhs)))
    (>= (max 0 (- rhs sum)))
    (= (abs (- sum rhs)))))

(defun rows-hold-within-p (problem values tolerance)
  "True when VALUES, an alist over every variable, misses no required row or
bound of PROBLEM by more than TOLERANCE times max(1, |rhs|)."
  (loop for (nil relation terms rhs) in (problem-rows problem)
        always (<= (row-excess relation (row-sum terms values) rhs)
                   (* tolerance (max 1 (abs rhs))))))

(defun row-of (problem id)
  "The row of PROBLEM with ID (EQUAL), a bound row included."
  (find id (problem-rows problem) :key #'first :test #'equal))

(defun certificate-part (solution key)
  "The part KEY of the certificate of SOLUTION."
  (getf (rest (solution-certificate solution)) key))

;;; What an answer must be

(defun expect-inexact (solution)
  "SOLUTION is not marked exact and states an accuracy the accepted suite
admits. Returns the accuracy."
  (let ((accuracy (solution-accuracy solution)))
    (ok (not (solution-exact-p solution)))
    (ok (and (rationalp accuracy) (plusp accuracy) (<= accuracy 1/1000)))
    accuracy))

(defun expect-optimum (problem solution values objective duals)
  "SOLUTION answers PROBLEM :optimal with VALUES, OBJECTIVE and DUALS (alists
of the non-zero ones, by row id), each within the accuracy it states, in
OSQP's doubles."
  (ok (eq (solution-status solution) :optimal))
  (let ((accuracy (expect-inexact solution))
        (found (solution-values solution))
        (found-duals (solution-duals solution)))
    (ok (equal (mapcar #'car found) (mapcar #'car values)))
    (ok (every #'double-p (mapcar #'cdr found)))
    (ok (every #'double-p (mapcar #'cdr found-duals)))
    (ok (loop for (name . expected) in values
              always (within-p (cdr (assoc name found)) expected accuracy)))
    (ok (if objective
            (within-p (solution-objective solution) objective accuracy)
            (null (solution-objective solution))))
    (ok (subsetp (mapcar #'car found-duals) (mapcar #'first (problem-rows problem))
                 :test #'equal))
    (ok (loop for (id) in (problem-rows problem)
              always (within-p (or (cdr (assoc id found-duals :test #'equal)) 0)
                               (or (cdr (assoc id duals :test #'equal)) 0)
                               accuracy)))))

(defun expect-farkas (problem solution)
  "SOLUTION answers PROBLEM :infeasible with multipliers that are a Farkas
certificate by arithmetic, within the accuracy it states: the largest is 1 in
absolute value, each sits on a side its row has, their combination of the
rows has no variable left, and its right-hand side is negative."
  (ok (eq (solution-status solution) :infeasible))
  (ok (null (solution-values solution)))
  (ok (null (solution-duals solution)))
  (let* ((accuracy (expect-inexact solution))
         (certificate (solution-certificate solution))
         (multipliers (certificate-part solution :multipliers))
         (names (mapcar #'variable-name (problem-variables problem))))
    (ok (eq (first certificate) :infeasible))
    (ok (consp multipliers))
    (ok (every (lambda (entry) (row-of problem (car entry))) multipliers))
    (ok (= (reduce #'max multipliers :key (lambda (entry) (abs (cdr entry)))
                                     :initial-value 0)
           1))
    ;; a multiplier on a side its row does not have is at most noise
    (ok (loop for (id . multiplier) in multipliers
              for relation = (second (row-of problem id))
              always (ecase relation
                       (<= (>= multiplier (- accuracy)))
                       (>= (<= multiplier accuracy))
                       (= t))))
    (ok (loop for name in names
              always (<= (abs (loop for (id . multiplier) in multipliers
                                    sum (* multiplier
                                           (or (cdr (assoc name (third (row-of problem id))))
                                               0))))
                         accuracy)))
    (ok (minusp (loop for (id . multiplier) in multipliers
                      sum (* multiplier (fourth (row-of problem id))))))))

(defun expect-unbounded (problem solution)
  "SOLUTION answers PROBLEM :unbounded with a point that is feasible and a ray
that stays feasible, improves the objective and has no curvature, each within
the accuracy it states. The largest entry of the ray is 1 in absolute value."
  (ok (eq (solution-status solution) :unbounded))
  (ok (null (solution-values solution)))
  (let* ((accuracy (expect-inexact solution))
         (certificate (solution-certificate solution))
         (point (certificate-part solution :values))
         (ray (certificate-part solution :ray))
         (names (mapcar #'variable-name (problem-variables problem)))
         (direction (loop for name in names
                          collect (cons name (or (cdr (assoc name ray)) 0)))))
    (ok (eq (first certificate) :unbounded))
    (ok (equal (mapcar #'car point) names))
    (ok (every #'double-p (mapcar #'cdr point)))
    (ok (rows-hold-within-p problem point accuracy))
    (ok (= (reduce #'max direction :key (lambda (entry) (abs (cdr entry)))
                                   :initial-value 0)
           1))
    ;; along the ray no row is left: the row of the ray against 0
    (ok (loop for (nil relation terms) in (problem-rows problem)
              always (<= (row-excess relation (row-sum terms direction) 0) accuracy)))
    (multiple-value-bind (sense terms constant quadratic)
        (problem-objective-terms problem)
      (declare (ignore constant))
      (let ((slope (row-sum terms direction)))
        (ok (ecase sense
              (:minimize (minusp slope))
              (:maximize (plusp slope)))))
      (ok (<= (abs (loop for ((x . y) . coefficient) in quadratic
                         sum (* coefficient
                                (cdr (assoc x direction))
                                (cdr (assoc y direction)))))
              accuracy)))))

(defun expect-out-of-budget (solution &optional (accuracy 1d-6))
  "SOLUTION is a :budget answer of a backend made with ACCURACY."
  (ok (eq (solution-status solution) :budget))
  (ok (not (solution-exact-p solution)))
  (ok (eql (solution-accuracy solution) (rational accuracy)))
  (ok (null (solution-values solution)))
  (ok (null (solution-objective solution)))
  (ok (null (solution-certificate solution))))

(defun expect-same-answer (problem solution status)
  "SOLUTION answers PROBLEM with STATUS as the kind of answer STATUS is."
  (ecase status
    (:optimal
     (ok (eq (solution-status solution) :optimal))
     (ok (rows-hold-within-p problem (solution-values solution)
                             (expect-inexact solution))))
    (:infeasible (expect-farkas problem solution))
    (:unbounded (expect-unbounded problem solution))))

;;; Fixed problems with an optimum. Each has its values, objective and duals
;;; worked out by hand in its docstring; FIXED-OPTIMUM gives them as data and
;;; tests/fixtures.lisp has the exact backends confirm them. Every optimum
;;; here is unique, with unique duals.

(defun production-problem ()
  "Maximise 3x + 4y on x + 2y <= 14 (c1), 3x - y >= 0 (c2), x - y <= 2 (c3),
x, y >= 0. The optimum is where c1 and c3 meet: (6 4), 34. Duals: y1 + y3 =
3 and 2 y1 - y3 = 4, so c1 7/3 and c3 2/3; c2 and the bounds are slack."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint c1 (<= (+ x (* 2 y)) 14))
                               (:constraint c2 (>= (- (* 3 x) y) 0))
                               (:constraint c3 (<= (- x y) 2)))
                :objective '(:maximize (+ (* 3 x) (* 4 y)))))

(defun free-problem ()
  "Minimise 2x + 3y + 10 on x + y = 4 (e), x - y <= 2 (h), both free. On
the line the cost is 22 - x, so x goes up to where h stops it: (3 1), 19.
Duals: e + h = 2 and e - h = 3, so e 5/2 and h -1/2."
  (make-problem :variables '(x y)
                :constraints '((:constraint e (= (+ x y) 4))
                               (:constraint h (<= (- x y) 2)))
                :objective '(:minimize (+ (* 2 x) (* 3 y) 10))))

(defun bounds-only-problem ()
  "Maximise 2x - 3y + z on 1 <= x <= 4, -2 <= y <= 2, z <= 5 and no
constraint: (4 -2 5), 19. The duals are the costs, on the bounds that hold."
  (make-problem :variables '((x :lower 1 :upper 4) (y :lower -2 :upper 2) (z :upper 5))
                :objective '(:maximize (+ (* 2 x) (* -3 y) z))))

(defun row-and-bound-problem ()
  "Minimise x + y on x + 2y >= 6 (r), x >= 0, 0 <= y <= 2. y is worth two
of x in r, so y goes to its upper bound and x makes up the rest: (2 2), 4.
Duals: r 1 (from x), and the upper bound of y 1 - 2 = -1."
  (make-problem :variables '((x :lower 0) (y :lower 0 :upper 2))
                :constraints '((:constraint r (>= (+ x (* 2 y)) 6)))
                :objective '(:minimize (+ x y))))

(defun thirds-problem ()
  "Maximise x + y on x + 2y <= 1 (p), 2x + y <= 1 (q), both free: the lines
meet at (1/3 1/3), 2/3, with duals 1/3 and 1/3. No double is 1/3."
  (make-problem :variables '(x y)
                :constraints '((:constraint p (<= (+ x (* 2 y)) 1))
                               (:constraint q (<= (+ (* 2 x) y) 1)))
                :objective '(:maximize (+ x y))))

(defun projection-problem (&optional (sense :minimize))
  "Minimise (x - 1)^2 + (y - 2)^2 on x + y <= 2 (c): the point of the line
x + y = 2 nearest to (1 2), which is (1/2 3/2), at 1/2. With the right-hand
side b the optimum is (3 - b)^2 / 2, so the dual of c is -(3 - b) = -1.
With SENSE :maximize the objective is negated: the same point, -1/2, dual 1."
  (make-problem :variables '(x y)
                :constraints '((:constraint c (<= (+ x y) 2)))
                :objective (ecase sense
                             (:minimize '(:minimize (+ (square (- x 1)) (square (- y 2)))))
                             (:maximize '(:maximize (- (+ (square (- x 1))
                                                          (square (- y 2)))))))))

(defun cross-term-problem ()
  "Minimise x^2 + x y + y^2 - 3x on x <= 1, y free. Without the bound the
gradient vanishes at (2 -1), beyond it, so x = 1 and then y = -1/2: -9/4.
With the bound u the optimum is 3u^2/4 - 3u, so its dual is 3u/2 - 3 = -3/2."
  (make-problem :variables '((x :upper 1) y)
                :objective '(:minimize (+ (square x) (* x y) (square y) (* -3 x)))))

(defun equality-problem ()
  "Minimise x^2 + y^2 + 5 on x + 2y = 5 (e): the point of the line nearest
to the origin, (1 2), at 10. With the right-hand side b the optimum is
b^2/5 + 5, so the dual of e is 2b/5 = 2."
  (make-problem :variables '(x y)
                :constraints '((:constraint e (= (+ x (* 2 y)) 5)))
                :objective '(:minimize (+ (square x) (square y) 5))))

(defun no-rows-problem ()
  "Minimise (x - 3)^2 + (y + 1)^2 + 2 with no constraint and no bound: (3
-1), 2, no duals. OSQP gets a problem without rows."
  (make-problem :variables '(x y)
                :objective '(:minimize (+ (square (- x 3)) (square (+ y 1)) 2))))

(defun fractions-problem ()
  "Maximise 3x + y on x/3 + y/7 <= 1 (r), 0 <= x <= 2, y free. A unit of r
is worth 9 through x and 7 through y, so x goes to its upper bound and y
takes the rest of r: (2 7/3), 25/3. Duals: r 7 (from y), and the upper bound
of x 3 - 7/3 = 2/3. The coefficients are fractions no double holds."
  (make-problem :variables '((x :lower 0 :upper 2) y)
                :constraints '((:constraint r (<= (+ (* 1/3 x) (* 1/7 y)) 1)))
                :objective '(:maximize (+ (* 3 x) y))))

(defparameter *fixed-optima*
  '(production free bounds-only row-and-bound thirds fractions projection
    projection-maximised cross-term equality no-rows)
  "The names FIXED-OPTIMUM knows.")

(defun fixed-optimum (name)
  "Four values for the fixed problem NAME: the problem, its optimal values,
its optimal objective and its non-zero duals."
  (ecase name
    (production
     (values (production-problem) '((x . 6) (y . 4)) 34 '((c1 . 7/3) (c3 . 2/3))))
    (free
     (values (free-problem) '((x . 3) (y . 1)) 19 '((e . 5/2) (h . -1/2))))
    (bounds-only
     (values (bounds-only-problem) '((x . 4) (y . -2) (z . 5)) 19
             '(((:upper x) . 2) ((:lower y) . -3) ((:upper z) . 1))))
    (row-and-bound
     (values (row-and-bound-problem) '((x . 2) (y . 2)) 4 '((r . 1) ((:upper y) . -1))))
    (thirds
     (values (thirds-problem) '((x . 1/3) (y . 1/3)) 2/3 '((p . 1/3) (q . 1/3))))
    (fractions
     (values (fractions-problem) '((x . 2) (y . 7/3)) 25/3 '((r . 7) ((:upper x) . 2/3))))
    (projection
     (values (projection-problem) '((x . 1/2) (y . 3/2)) 1/2 '((c . -1))))
    (projection-maximised
     (values (projection-problem :maximize) '((x . 1/2) (y . 3/2)) -1/2 '((c . 1))))
    (cross-term
     (values (cross-term-problem) '((x . 1) (y . -1/2)) -9/4 '(((:upper x) . -3/2))))
    (equality
     (values (equality-problem) '((x . 1) (y . 2)) 10 '((e . 2))))
    (no-rows
     (values (no-rows-problem) '((x . 3) (y . -1)) 2 '()))))

;;; Fixed problems without an optimum

(defun two-rows-problem ()
  "x >= 5 (a) and x <= 3 (b) cannot both hold; y <= 10 (idle) has no part
in it. b - a reads 0 <= -2."
  (make-problem :variables '(x y)
                :constraints '((:constraint a (>= x 5))
                               (:constraint b (<= x 3))
                               (:constraint idle (<= y 10)))))

(defun three-rows-problem ()
  "x + y <= 2 (a), x >= 2 (b), 2y >= 1 (c): b and c need x + y >= 5/2.
a - b - c/2 reads 0 <= -1/2. It has an objective, which changes nothing."
  (make-problem :variables '(x y)
                :constraints '((:constraint a (<= (+ x y) 2))
                               (:constraint b (>= x 2))
                               (:constraint c (>= (* 2 y) 1)))
                :objective '(:minimize x)))

(defun row-against-bounds-problem ()
  "x + y >= 5 (c) with x <= 1 and y <= 2: at most 3. The certificate needs
the two upper bounds: upper x + upper y - c reads 0 <= -2."
  (make-problem :variables '((x :upper 1) (y :upper 2))
                :constraints '((:constraint c (>= (+ x y) 5)))))

(defun row-below-lower-problem ()
  "x <= 1 (r) with x >= 3: r - lower x reads 0 <= -2."
  (make-problem :variables '((x :lower 3))
                :constraints '((:constraint r (<= x 1)))))

(defun equality-against-bounds-problem ()
  "x + y = 1 (e) with x >= 1 and y >= 1: at least 2. e - lower x - lower y
reads 0 <= -1: an equality takes a multiplier of either sign."
  (make-problem :variables '((x :lower 1) (y :lower 1))
                :constraints '((:constraint e (= (+ x y) 1)))))

(defun infeasible-and-unbounded-problem ()
  "Minimise x on y >= 1 (lo) and y <= 0 (hi), x free: the objective falls
for ever along -x, and no point is feasible. The answer is :infeasible: hi -
lo reads 0 <= -1."
  (make-problem :variables '(x y)
                :constraints '((:constraint lo (>= y 1))
                               (:constraint hi (<= y 0)))
                :objective '(:minimize x)))

(defun crossed-bounds-problem ()
  "lower 3 above upper 1 on x: infeasible whatever the rest says."
  (make-problem :variables '((x :lower 3 :upper 1) (y :lower 0))
                :constraints '((:constraint r (<= (+ x y) 10)))
                :objective '(:minimize y)))

(defun false-row-problem (&optional (relation '(<= 1 0)))
  "A constant row that is false (never), after one that can hold (fine)."
  (make-problem :variables '(x)
                :constraints `((:constraint fine (<= x 4))
                               (:constraint never ,relation))))

(defun half-line-problem ()
  "Minimise x on x <= 3 (c): unbounded along -x, the only direction."
  (make-problem :variables '(x)
                :constraints '((:constraint c (<= x 3)))
                :objective '(:minimize x)))

(defun infeasible-problem (name)
  "The fixed infeasible problem NAME."
  (ecase name
    (two-rows (two-rows-problem))
    (three-rows (three-rows-problem))
    (row-against-bounds (row-against-bounds-problem))
    (row-below-lower (row-below-lower-problem))
    (equality-against-bounds (equality-against-bounds-problem))
    (infeasible-and-unbounded (infeasible-and-unbounded-problem))
    (crossed-bounds (crossed-bounds-problem))
    (false-row (false-row-problem))))

(defun line-problem ()
  "Maximise x + y on x = 2y (e), both free: unbounded along the line, in
the direction (1 1/2) and no other."
  (make-problem :variables '(x y)
                :constraints '((:constraint e (= x (* 2 y))))
                :objective '(:maximize (+ x y))))

(defun flat-quadratic-problem ()
  "Minimise x + y^2 on y >= 0, x free: convex, with curvature in y only, so
the objective falls for ever along -x."
  (make-problem :variables '(x (y :lower 0))
                :objective '(:minimize (+ x (square y)))))

;;; Generated data. A linear congruential generator of our own, so that a
;;; seed names the same problem on every Lisp.

(defun make-generator (seed)
  "A function of one argument N: the next pseudo-random integer in [0, N)."
  (let ((state (mod (+ (* seed 7919) 104729) 2147483647)))
    (lambda (n)
      (setf state (mod (* state 48271) 2147483647))
      (mod (floor state 16) n))))

(defun numbered-name (prefix index)
  (intern (format nil "~A~D" prefix index) '#:optimize-backend-osqp/tests))

;;; Strictly convex problems. The objective is a sum of weighted squares
;;; (x_j - t_j)^2 over every variable plus the square of one linear form, so
;;; its Hessian is positive definite; the bounds and the rows are made around
;;; one point, so the problem is feasible. Such a problem has exactly one
;;; optimal point.

(defun convex-problem (seed variables constraints)
  "The strictly convex, feasible problem SEED names: VARIABLES variables V0,
V1, ... (free, bounded below, above or boxed) and CONSTRAINTS rows R0, R1,
... with coefficients in [-3, 3]."
  (let* ((next (make-generator seed))
         (names (loop for j below variables collect (numbered-name "V" j)))
         (point (loop repeat variables collect (- (funcall next 9) 4)))
         (targets (loop repeat variables collect (- (funcall next 21) 10)))
         (weights (loop repeat variables collect (1+ (funcall next 3))))
         (mix (loop repeat variables collect (- (funcall next 5) 2)))
         (variable-forms
           (loop for name in names
                 for z in point
                 collect (ecase (funcall next 4)
                           (0 name)
                           (1 (list name :lower (- z (funcall next 3))))
                           (2 (list name :upper (+ z (funcall next 3))))
                           (3 (let* ((below (1+ (funcall next 3)))
                                     (above (1+ (funcall next 3))))
                                (list name :lower (- z below) :upper (+ z above)))))))
         (rows
           (loop for i below constraints
                 collect (let* ((coefficients (loop repeat variables
                                                    collect (- (funcall next 7) 3)))
                                (at (reduce #'+ (mapcar #'* coefficients point)))
                                (form `(+ ,@(loop for c in coefficients
                                                  for name in names
                                                  collect `(* ,c ,name))))
                                (kind (funcall next 3))
                                (slack (funcall next 4)))
                           `(:constraint ,(numbered-name "R" i)
                                         ,(ecase kind
                                            (0 `(<= ,form ,(+ at slack)))
                                            (1 `(>= ,form ,(- at slack)))
                                            (2 `(= ,form ,at))))))))
    (make-problem
     :variables variable-forms
     :constraints rows
     :objective `(:minimize
                  (+ ,@(loop for name in names
                             for weight in weights
                             for target in targets
                             collect `(* ,weight (square (- ,name ,target))))
                     (square (+ ,@(loop for c in mix
                                        for name in names
                                        collect `(* ,c ,name)))))))))

;;; Least-squares layouts: N panels share a width. Each panel has a least
;;; width (a lower bound), the widths add up to the whole (the one required
;;; row, total), and each panel has a width it would like, as a weak wish
;;; with a weight; the weak level is squared. The protocol solves it by
;;; stages. The optimum is unique and known without a solver: with a
;;; multiplier L on the sum, panel i takes max(least_i, wish_i - L / (2
;;; w_i)), and the sum falls as L grows, piece by piece linear, so the L at
;;; which it is the width is found in exact arithmetic.

(defun layout-data (seed panels)
  "Four values for the layout SEED names: the least widths, the wished
widths, the weights and the whole width, with room above the least widths."
  (let* ((next (make-generator seed))
         (least (loop repeat panels collect (+ 20 (funcall next 40))))
         (wishes (loop for l in least collect (+ l (funcall next 200))))
         (weights (loop repeat panels collect (1+ (funcall next 4))))
         (width (+ (reduce #'+ least) (* panels (+ 10 (funcall next 60))))))
    (values least wishes weights width)))

(defun layout-names (panels)
  (loop for i below panels collect (numbered-name "PANEL" i)))

(defun layout-problem (seed panels)
  "The layout SEED names, of PANELS panels PANEL0, PANEL1, ..."
  (multiple-value-bind (least wishes weights width) (layout-data seed panels)
    (let ((names (layout-names panels)))
      (make-problem
       :variables (loop for name in names for l in least collect (list name :lower l))
       :constraints (cons `(:constraint total (= (+ ,@names) ,width))
                          (loop for name in names
                                for wish in wishes
                                for weight in weights
                                for i from 0
                                collect `(:constraint ,(numbered-name "WISH" i)
                                                      (= ,name ,wish)
                                                      :strength (:weak ,weight))))
       :violation :squared))))

(defun layout-optimum (seed panels)
  "The optimal widths of the layout SEED names, exact, in panel order."
  (multiple-value-bind (least wishes weights width) (layout-data seed panels)
    (flet ((widths (multiplier)
             (loop for l in least
                   for wish in wishes
                   for weight in weights
                   collect (max l (- wish (/ multiplier (* 2 weight)))))))
      (let* ((breaks (sort (remove-duplicates
                            (loop for l in least
                                  for wish in wishes
                                  for weight in weights
                                  collect (* 2 weight (- wish l))))
                           #'<))
             (multiplier
               (if (<= (reduce #'+ (widths (first breaks))) width)
                   ;; below the first break no panel is at its least width
                   (/ (- (reduce #'+ wishes) width)
                      (loop for weight in weights sum (/ 1 (* 2 weight))))
                   (loop for (low high) on breaks
                         for at-low = (reduce #'+ (widths low))
                         for at-high = (reduce #'+ (widths high))
                         when (<= at-high width)
                           return (+ low (* (- high low)
                                            (/ (- at-low width) (- at-low at-high))))))))
        (widths multiplier)))))
