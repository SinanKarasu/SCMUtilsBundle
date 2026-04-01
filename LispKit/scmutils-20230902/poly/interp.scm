;;; Given a list of distinct abscissas xs = (x1 x2 ... xn) and a list
;;; of ordinates ys = (y1 y2 ... yn), return the Lagrange interpolation
;;; polynomial through the points (x1, y1), (x2, y2), ... (xn, yn).

;;; Edited by GJS 10Jan09

;;; This version, in the file interp.scm, is numerical.
;;; It is loaded into scmutils-base-environment.
;;; There is also a generic version in the file interp-generic.scm.
;; [scmutils-lispkit] stripped MIT declare form

(define (lagrange-interpolation-function ys xs)
  (let ((n (length ys)))
    (assert (fix:= (length xs) n))
    (lambda (x)
      (reduce + :zero
              (generate-list n
                (lambda (i)
                  (/ (reduce * :one
                       (generate-list n
                         (lambda (j)
                           (if (fix:= j i)
                               (list-ref ys i)
                               (- x (list-ref xs j))))))
                     (let ((xi (list-ref xs i)))
                       (reduce * :one
                         (generate-list n
                           (lambda (j)
                             (cond ((fix:< j i) (- (list-ref xs j) xi))
                                   ((fix:= j i) (expt :-one i))
                                   (else (- xi (list-ref xs j)))))))))))))))
