;;;; Scheme evaluator extensions for algebra.
;;;
;;; [scmutils-lispkit] MIT Scheme installs these features through its
;;; condition/restart machinery and evaluator hooks. LispKit does not expose
;;; compatible hooks at the Scheme level, so this bundle-local port keeps the
;;; public flags and wrapper procedures that downstream SCMUtils code expects
;;; while making the evaluator-specific pieces explicit no-ops.

;;; Extension of Scheme for application of non-procedures in operator position.

(define *enable-generic-apply* true)

(define (inapplicable-object/operator condition)
  (error "SCMUtils generic apply restart is unavailable in LispKit"
         condition))

(define (apply-extension-init)
  'unsupported-in-lispkit)

;;; Extension of Scheme for self-evaluating unbound variables.
;;; Later code calls this as a dynamic wrapper, so preserve the shape even
;;; though LispKit does not expose the same condition hook interface.
(define (with-self-evaluating-unbound-variables thunk)
  (thunk))

;;; Extension of Scheme for allowing symbolic literals to be applied.
;;; *enable-generic-apply* is tested in applicable-literal?, used in g:apply.

(define *enable-literal-apply* #f)

(define (with-literal-apply-enabled thunk)
  (fluid-let ((*enable-literal-apply* #t))
    (thunk)))

;;; This allows literal functions to be reconstructed.

(define (with-literal-reconstruction-enabled thunk)
  (fluid-let ((*literal-reconstruction* #t))
    (thunk)))

;;; Sometimes this saves the butt of a number jockey.
;;; MIT Scheme uses a specific floating-point-underflow restart here. We keep
;;; the wrapper so call sites remain portable within the bundle.
(define (with-underflow->zero thunk)
  (thunk))
