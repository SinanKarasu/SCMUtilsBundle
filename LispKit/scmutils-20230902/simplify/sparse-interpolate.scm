                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;         Sparse Multivariate Polynomial Interpolation 
;;;         a probabilistic method based on Richard Zippel's
;;;          "Interpolating Polynomials From Their Values"
;;;   TR89-963, Department of CS, Cornell University, January 1989
;;;      coded and debugged by Gerald Jay Sussman and Dan Zuras  
;;;                        June 1998                  

;;; This code differs from Zippel's in that it does not use modular
;;; arithmetic.  This makes the idea stand out in stark contrast
;;; without the confusing complications introduced by those
;;; optimizations.

;; [scmutils-lispkit] stripped MIT declare form

;;; Given a polynomial function f of arity n and maximum degree d, to
;;; find a representation for the terms of the polynomial.

(define (sparse-interpolate f n d)
  (let* ((rargs0 (generate-list (fix:- n 1) interpolate-random))
	 (f1 (lambda (x) (apply f x rargs0)))
	 (p1 (univariate-interpolate f1 d)))
    (let stagelp			;p has k vars interpolated
	((k 1) (p p1) (rargs rargs0))
      (if (fix:= k n)
	  p
	  (let* ((fk
		  (lambda (xk+1)
		    (lambda x1-xk
		      (apply f (append x1-xk (list xk+1) (cdr rargs))))))
		 (xk+1s
		  (generate-list (fix:+ d 1) interpolate-random))
		 (ps
		  (map (lambda (xk+1)
			 (interpolate-skeleton (fk xk+1) p))
		       xk+1s))
		 (css
		  (list-transpose
		   (map (lambda (p)
			  (map sparse-coefficient p))
			ps))))
	    (let ((cps
		   (let clp ((css css))
		     (if (null? css)
			 '()
			 (univariate-interpolate-values xk+1s (car css)
			  (lambda (cp) (cons cp (clp (cdr css))))
			  (lambda () (stagelp k p rargs)))))))
	      (stagelp (fix:+ k 1) (expand-poly p cps) (cdr rargs))))))))

  
                   
                                                                   
  
   
                                                                 
  

(define *interpolate-skeleton-using-vandermonde* #t)

(define (interpolate-skeleton f skeleton-polynomial)
  (let ((skeleton (map sparse-exponents skeleton-polynomial))
	(arity (length (sparse-exponents (car skeleton-polynomial)))))
    (if *interpolate-skeleton-using-vandermonde*
        (let try-again ((args (generate-list arity interpolate-random)))
	  (let* ((ones (make-list arity 1))
		 (ks
		  (map (lambda (exponent-list)
			 (apply * (map expt args exponent-list)))
		       skeleton))
		 (ws
		  (let lp ((i (length ks)) (argl ones) (fs '()))
		    (if (fix:= i 0)
			(reverse! fs)
			(lp (fix:- i 1)
			    (map * argl args)
			    (cons (apply f argl) fs))))))
	    (solve-vandermonde-t-system ks ws
	      (lambda (coefficients)
		(filter (lambda (term)
			  (not (zero? (sparse-coefficient term))))
			(map (lambda (exponent-list coefficient)
			       (sparse-term exponent-list coefficient))
			     skeleton
			     coefficients)))
	      (lambda ()
		(try-again (generate-list arity interpolate-random))))))
	(let ((new-args
	       (lambda ()
		 (generate-list (length skeleton-polynomial)
				(lambda (i)
				  (generate-list arity interpolate-random))))))
	  (let try-again ((trial-arglists (new-args)))
	    (let ((matrix
		   (matrix-by-row-list
		    (map (lambda (argument-list)
			   (map (lambda (exponent-list)
				  (apply * (map expt argument-list exponent-list)))
				skeleton))
			 trial-arglists)))
		  (values
		   (map (lambda (argl) (apply f argl))
			trial-arglists)))
	      (lu-solve matrix
			(list->vector values)
			(lambda (coefficients)
			  (filter (lambda (term)
				    (not (zero? (sparse-coefficient term))))
				  (map (lambda (exponent-list coefficient)
					 (sparse-term exponent-list coefficient))
				       skeleton
				       (vector->list coefficients))))
			(lambda (ignore) (try-again (new-args))))))))))

  
                     
                                                 
                                            
                                                 
  

(define (expand-poly p cps)
  (sort
   (apply append
	  (map (lambda (skel-term cp)
		 (let ((old-exponents (sparse-exponents skel-term)))
		   (map (lambda (coeff-term)
			  (sparse-term
			   (append old-exponents (sparse-exponents coeff-term))
			   (sparse-coefficient coeff-term)))
			cp)))
	       p cps))
   sparse-term->))

  
                                                           
                           
                 
                           
                               
                                                                                     
  


;;; f is a univariate polynomial function.  
;;; d+1 is the number of unknown coefficients.
;;; (usually d is the degree of the polynomial)

(define (univariate-interpolate f d)
  (let* ((xs (generate-list (+ d 1) interpolate-random))
	 (fs (map f xs)))
    (univariate-interpolate-values
     xs
     fs
     (lambda (poly) poly)
     (lambda () (univariate-interpolate f d)))))

(define (univariate-interpolate-values xs fs succeed fail)
  (solve-vandermonde-system xs fs
    (lambda (coefficients)
      (succeed (reverse
		(filter (lambda (term)
			  (not (zero? (sparse-coefficient term))))
			(map (lambda (exponent coefficient)
			       (sparse-term (list exponent)
					    coefficient))
			     (iota (length xs))
			     coefficients)))))
    fail))


(define *interpolate-size* 10000)

(define (interpolate-random i)
  (+ (random *interpolate-size*) 1))

  
                       
                                                 
   
                                                 
  

  
                                                              
                        
                                  
                               
           
                        
                      
                                  
               
          
                      
                   
                        
                     
                             
                                                  
                                           
                                    
                    
               
                                      
                              

                                                                         
                 
                                                 
                                           
                         
                                          
                            
                        
                                             
                           
                                                                 
                                        
                
                 
                                                      
           
                        
                                             
                           
                                                   
                 
                       
                                        
     
                      

                    
                 
           
                       
                         

                                                            
                              
  
