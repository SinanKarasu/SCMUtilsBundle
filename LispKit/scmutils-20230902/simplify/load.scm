                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Simplifier loader

;;; Canonical simplifiers are based on Rational Canonical Form,
;;;  which is, in turn, based on Polynomial Canonical Form.

;;;The following two files must be loaded in the given order.
(load "pcf"      scmutils-base-environment)
(load "rcf"      scmutils-base-environment)


;;; We need flattened polynomials to support rule-based simplifiers.

(load "fpf" scmutils-base-environment)


;;; Canonical simplifiers are glued together with SIMPLIFY.

(load "simplify" scmutils-base-environment)

(load "split-poly" scmutils-base-environment)

;;; Rule-based simplifiers

(load "symbenv" scmutils-base-environment)

(define rule-environment symbolic-environment)

(define (rule-memoize f) f)
;;; (define (rule-memoize f) (linear-memoize-1arg f))
;;; (define (rule-memoize f) (linear-memoize f))
;;; (define (rule-memoize f) (hash-memoize f))
;;; (define (rule-memoize f) (hash-memoize-1arg f))

(load "syntax" scmutils-base-environment)
(load "rule-syntax" scmutils-base-environment)
(load "matcher" scmutils-base-environment)
(load "rule-simplifier" scmutils-base-environment)
(load "rules" rule-environment)
(load "expand-nary" rule-environment)

(for-each (lambda (name)
	    ;; [scmutils-lispkit] explicit MIT environment links are not
	    ;; available in the bootstrap loader, so publish the initialized
	    ;; rule-environment bindings into the shared base environment.
	    (if (and (environment-bound? rule-environment name)
		     (environment-initialized? rule-environment name))
		(publish-binding! scmutils-base-environment
				  name
				  (environment-lookup rule-environment name))
		name))
	  '(;; Useful simplifiers
	    ->poisson-form
	    new-simplify
	    easy-simplify
	    full-simplify

	    expand-nary

            logexp
            simsqrt
            sqrt-expand
            sqrt-contract
            specfun->logexp
            logexp->specfun
            log-expand
            log-contract
            exp-expand
            exp-contract
            canonicalize-partials

            trig->sincos
            sincos->trig
            triginv
            special-trig
            angular-parity
            expand-multiangle
            trig-sum-to-product
            trig-product-to-sum
            contract-expt-trig
            half-angle
            sin^2->cos^2
            cos^2->sin^2
            sincos-flush-ones
            flush-obvious-ones
            sincos-random
            sincos->exp1
            sincos->exp2
            exp->sincos
	    trigexpand
	    trigcontract

            complex-rules
            
            divide-numbers-through

	    ;; Boolean simplifier controls.
	    log-exp-simplify
	    sqrt-expt-simplify
	    sqrt-factor-simplify
            aggressive-atan-simplify
	    inverse-simplify
            sin-cos-simplify
            half-angle-simplify
	    ignore-zero-simplify
	    commute-partials-simplify
	    divide-numbers-through-simplify
	    trig-product-to-sum-simplify

	    log-exp-simplify?
	    sqrt-expt-simplify?
	    sqrt-factor-simplify?
            aggressive-atan-simplify?
	    inverse-simplify?
            sin-cos-simplify?
            half-angle-simplify?
	    commute-partials?
	    divide-numbers-through-simplify?
	    trig-product-to-sum-simplify?

	    ))
#;
(define (default-simplify exp)
  (new-simplify (expression exp)))

(load "default" scmutils-base-environment)

(load "sparse-load" scmutils-base-environment)
