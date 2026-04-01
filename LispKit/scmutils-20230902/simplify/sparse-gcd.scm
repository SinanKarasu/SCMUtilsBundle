                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;             Sparse Multivariate Polynomial GCD 
;;;    a probabilistic method inspired by Richard Zippel's thesis
;;;      coded and debugged by Gerald Jay Sussman and Dan Zuras  
;;;              June 1998, refactored by GJS Feb 2011.

;;; This code differs from Zippel's in that it does not use modular
;;; arithmetic or do anything special with the Vandermonde matrices
;;; that arise in the problem.  This makes the idea of using sparse
;;; interpolation stand out in stark contrast without the confusing
;;; complications introduced by those optimizations.

;; [scmutils-lispkit] stripped MIT declare form

;;; Given pcfs or fpfs
(define (poly/gcd-sparse u v)  
  (gcd-check-same-arity u v)
  (poly/gcd/sparse (poly->sparse u) (poly->sparse v)
    (lambda (g)
      (sparse->poly g (gcd-target-type u)))
    (lambda () #f)))

(define (poly/gcd/sparse su sv win lose)
  (let ((n (length (sparse-exponents (car su)))))
    (if (not (fix:= n (length (sparse-exponents (car sv)))))
	(error "Unequal arities--poly/gcd/sparse" su sv))		    
    (if (or (there-exists? su
			   (lambda (term)
			     (let ((c (sparse-coefficient term)))
			       (or (not (number? c)) (inexact? c)))))
	    (there-exists? sv
			   (lambda (term)
			     (let ((c (sparse-coefficient term)))
			       (or (not (number? c)) (inexact? c))))))
	(win (sparse-one n))
	(sparse-gcd su sv win lose))))

(define (sparse-gcd u v win lose)
  (sparse-gcd-wrapper u v win lose
    (lambda (P Q win lose)
      (let ((n (length (sparse-exponents (car P))))
	    (dPs (map (lambda (l) (apply max l))
		      (list-transpose (map car P))))
	    (dQs (map (lambda (l) (apply max l))
		      (list-transpose (map car Q)))))
	(let ((ds (map min dPs dQs)))
	  ;; ds is the list of the maximum possible degree for each
	  ;; variable in any possible gcd of P and Q.
	  (if (all-zeros? ds)		;No variables in common.
	      (win (sparse-one n))
	      (if *heuristic-sparse-gcd-enabled*
		  (sparse-heuristic-gcd P Q n ds
                     win
		     (lambda ()
		       (sparse-multivariate-gcd P Q n ds win lose)))
		  (sparse-multivariate-gcd P Q n ds win lose))))))))

(define *heuristic-sparse-gcd-enabled* #t)

;;; The purpose of sparse-gcd-wrapper is to remove and replace the
;;; content, so as to present sparse-heuristic-gcd and
;;; sparse-multivariate-gcd programs with primitive polynomials.  The
;;; sparse-content is defined to include the largest monomial factor,
;;; thus lowering the degree as much as possible.

(define (sparse-gcd-wrapper u v win lose further-work)
  (cond ((null? u) (win v))
	((null? v) (win u))
	((sparse-univariate? u)
	 (win (sparse-univariate-gcd u v)))
	((simple:equal? u v) (win u))
	((sparse-one? u) (win u))
	((sparse-one? v) (win v))
	(else
	 (let ((uc (sparse-content u)) (vc (sparse-content v))
	       (win (lambda (g) (win (sparse-abs g)))))
	   (if (sparse-one-term? uc)
	       (if (sparse-one-term? vc)
		   (further-work u v win lose)
		   (further-work u (sparse-normalize v vc) win lose))
	       (if (sparse-one-term? vc)
		   (further-work (sparse-normalize u uc) v win lose)
		   (let ((c (sparse-monomial-gcd uc vc)))
		     (if (sparse-one-term? c)
			 (further-work (sparse-normalize u uc)
				       (sparse-normalize v vc)
				       win lose)
			 (further-work (sparse-normalize u uc)
				       (sparse-normalize v vc)
				       (lambda (g)
					 (win (sparse-scale g c)))
				       lose)))))))))

(define (sparse-monomial-gcd m1 m2)
  (sparse-term (map min (sparse-exponents m1) (sparse-exponents m2))
	       (base/gcd (sparse-coefficient m1) (sparse-coefficient m2))))

(define (sparse-content poly)
  (let lp ((p (cdr poly)) (ans (car poly)))
    (cond ((null? p) ans)
	  ((sparse-one-term? ans) ans)
	  (else (lp (cdr p) (sparse-monomial-gcd (car p) ans))))))

;;; sparse-heuristic-gcd is a quick-and-dirty test for GCD=1 before
;;; trying something more general and more expensive.

;;; Idea: let P,Q be polynomials, and let x0 be random numerical
;;; arguments.

;;;                 gcd
;;;  P(x),  Q(x) |------------> G(x)
;;;   -      -                   -
;;;   |      |                   |
;;;   |      |                   |
;;;   |      |                   |
;;;   V      V      gcd          V  
;;;  P(x0), Q(x0) |-----> G'= K*G(x0)

;;; If x0 is big enough, then G'=1 is good evidence that G(x)=1.

;;; It is assumed that the arities are the same and at least one.  It
;;; is also assumed that these polys have no content.

;;; It calls the win continuation with the sparse one polynomial if it
;;; succeeds and the lose continuation with no arguments if it fails.

;;; The maximum possible degree of the gcd in each variable is the
;;; minimum of the max in each input polynomial.

;;; If this many experiments yield 1 we conclude that gcd=1
(define *heuristic-sparse-gcd-trials* 4)

;;; Effectiveness Statistics
(define *heuristic-sparse-gcd-win* 0)
(define *heuristic-sparse-gcd-lose* 0)
(define *heuristic-sparse-gcd-bad-decision* 0)
;;; See end of file for experiments that show this is valuable.

(define (sparse-heuristic-gcd p1 p2 n ds win lose)
  (let lp ((trials 0) (args (generate-list n interpolate-random)))
    (if (fix:= trials *heuristic-sparse-gcd-trials*)
	(begin (set! *heuristic-sparse-gcd-win*
		     (+ *heuristic-sparse-gcd-win* 1))
	       (win (sparse-one n)))
	(let ((v1 (sparse-evaluate p1 args))
	      (v2 (sparse-evaluate p2 args)))
	  (cond ((= (base/gcd v1 v2) 1)
		 (lp (fix:+ trials 1)
		     (generate-list n interpolate-random)))
		(else
		 (set! *heuristic-sparse-gcd-lose*
		       (+ *heuristic-sparse-gcd-lose* 1))
		 (lose)))))))


;;; sparse-multivariate-gcd is the actual sparse gcd program.
;;; It calls the win continuation with the gcd sparse polynomial if it
;;; succeeds and the lose continuation with no arguments if it fails.

;;; It is assumed that the arities are the same and at least one.  It
;;; is also assumed that these polys have no content.

;;; The maximum possible degree of the gcd in each variable is the
;;; minimum of the max in each input polynomial.

;;; These are used to put bounds on the skeletons to be interpolated.
;;; We also sort the indeterminates to minimize computation.

(define (sparse-multivariate-gcd P Q n ds win lose)
  ;; The continuations win = (lambda (g) ...); lose = (lambda () ...)
  (define (adjust P permutation)
    (map (lambda (term)
	   (sparse-term (permutation (sparse-exponents term))
			(sparse-coefficient term)))
	 P))
  (sort-and-permute ds <
    (lambda (ods nds perm iperm)
      (if (simple:equal? ods nds)
	  (sparse-multivariate-gcd-helper P Q n ods
            (lambda (g)
              (if (null? g)
	          (win (sparse-one n))
		  (win
	            (sparse-normalize g
		      (sparse-constant-term n
               	        (sparse-base-content g))))))
	    lose)
	  (sparse-multivariate-gcd-helper (adjust P perm) (adjust Q perm) n nds
            (lambda (g)
              (if (null? g)
	          (win (sparse-one n))
		  (win
		    (adjust (sparse-normalize g
		              (sparse-constant-term n
               	                (sparse-base-content g)))
			    iperm))))
	    lose)))))

;;; How hard are we willing to try for this gcd?

(define *sgcd-restart-limit* 200)
(define *sgcd-stage-limit* 2)


;;; Debugging stuff

(define *sgcd-wallp* #f)
(define *sgcd-tuning* #f)

(define (sparse-multivariate-gcd-helper P Q n ds win lose)
  ;; P, Q of arity n (They have n indeterminates.)  
  ;; ds is the n-long list of maximum degrees for each of the indeterminates.
  ;; The continuations win = (lambda (g) ...); lose = (lambda () ...)
  (if *sgcd-wallp* (pp `(sparse-gcd: (P ,P) (Q ,Q) (n ,n) (ds ,ds))))
  ;; The following is a piece of shit and a bad idea...
  (reset-interpolation-args! ds
			     (apply max
				    (map magnitude (map sparse-coefficient P)))
			     (apply max
				    (map magnitude (map sparse-coefficient Q))))

  ;; Now for the real stuff
  (let restart ((restart-count 0))
    (if *sgcd-wallp* (pp `(restart ,restart-count)))
    (if (or (fix:> restart-count *sgcd-restart-limit*)
	    (allocated-time-expired?))
	(lose) 				;failed!
	(let* ((rargs0 (make-interpolation-args (- n 1)))
	       (P0 (sparse-evaluate> P rargs0))
	       (Q0 (sparse-evaluate> Q rargs0))
	       (g0 (sparse-univariate-gcd P0 Q0)))
	  ;; P0&Q0 are univariate polys obtained from P&Q by replacing the
	  ;; rightmost arguments with n-1 random numbers.  Thus the argument
	  ;; with index 0 is an indeterminate.  g0 is their univariate GCD.
	  ;; These will be used to start the process.  In the kth stage we
	  ;; determine g_k, the GCD of Pk and Qk, where the arguments [0,k] are
	  ;; indeterminates.  When k=n-1 Pk and Qk are P and Q.  The g resulting
	  ;; from that will then be the GCD of P&Q.
	  (if *sgcd-wallp*
	      (pp `(restarted (rargs0 ,rargs0) (P0 ,P0) (Q0 ,Q0) (g0 ,g0))))

	  (let stagelp ((k 1) (g g0) (rargs rargs0) (stage-fail-count 0))	
	    (cond ((sparse-zero? g)	;if P/=0 and Q/=0 then g/=0
		   (if *sgcd-wallp* (pp `(g=zero! ,k ,rargs)))
		   (restart (fix:+ restart-count 1)))
		  ((fix:= k n)
		   (if *sgcd-tuning*
		       (pp
			`(restarts= ,restart-count P= ,P Q= ,Q G= ,g n= ,n ds= ,ds)))
		   (win g))
		  ((fix:> stage-fail-count *sgcd-stage-limit*)
		   (restart (fix:+ restart-count 1)))
		  ((and (not (fix:= k (fix:- n 1))) (= (list-ref ds k) 0))
		   (stagelp (fix:+ k 1)
			    (map (lambda (term)
				   (sparse-term (append (sparse-exponents term) '(0))
						(sparse-coefficient term)))
				 g)
			    (cdr rargs)
			    0))

		  ;;  g=g_k-1 has k indeterminates and nterms terms.
		  ;; We can solve for the coefficients of those terms
		  ;; if we have values for gk, at a suitable number of
		  ;; sample points, by solving the linear equations
		  ;; resulting from substituting each of n sets of k
		  ;; numbers for the k indeterminates with the
		  ;; corresponding RHS being the value of g_k for that
		  ;; set of k arguments.
		  (else
		   (let* (;; To avoid interpolating all possible terms
			  ;; we use the skeleton of g_k-1 to guide
			  ;; which terms may appear in g_k that we
			  ;; need to determine.
			  (skeleton (map sparse-exponents g))
			  (nterms (length skeleton))
			  (trial-arglists
			   (generate-list nterms
			     (lambda (i)
			       (make-interpolation-args k))))
			  ;; But the undetermined coefficients of the nterms of
			  ;; the skeleton of g are polynomials of arity n-k.  We
			  ;; can solve only for univariate stuff, so we make
			  ;; Pk,Qk have arity k+1, by evaluating for the
			  ;; rightmost n-(k+1) arguments.  Then, by evaluating
			  ;; these for the first k arguments with the arglist
			  ;; arguments, and getting the GCDs of those, we get
			  ;; univariate Gks.  All of these must be values of the
			  ;; same Gk, so the skeletons must be the same to
			  ;; proceed.
			  (Pk (sparse-evaluate> P (cdr rargs)))
			  (Qk (sparse-evaluate> Q (cdr rargs)))
			  (Gks (map
				(lambda (arglist)
				  (sparse-univariate-gcd
				   (sparse-evaluate< Pk arglist)
				   (sparse-evaluate< Qk arglist)))
				trial-arglists))
			  (GkSkels (map (lambda (Gk)
					  (map sparse-exponents Gk))
					Gks))
			  (nGkTerms (length (car GkSkels)))
			  (maxGkTerms (fix:+ (list-ref ds k) 1)))
		     (if *sgcd-wallp*
			 (pp `(stage (k ,k) (g ,g) (rargs ,rargs)
			       (skeleton ,skeleton)
			       (Pk ,Pk) (Qk ,Qk)
			       (trial-arglists ,trial-arglists)
			       (Gks ,Gks) (GkSkels ,GkSkels))))

		     ;; If the interpolation skeletons are not all equal, the
		     ;; random numbers were probably not good enough.  Once we
		     ;; have good enough Gks, we can be sure that the order of
		     ;; Gk is not greater than the min of the max orders of the
		     ;; kth variable in the initial P and Q.  This tells us m,
		     ;; the number of terms we need to get for Gk, and thus for
		     ;; each of the coefficients of the skeleton of g=g_k-1.  So
		     ;; we have a two layer interpolation.  We invert M and get
		     ;; solutions for the coefficients of the g skeleton for
		     ;; each of m random values for the kth argument of gk.  We
		     ;; then univariate interpolate for each of the coefficients
		     ;; of gk.  This gk is a candidate for the gcd of Pk&Qk.  If
		     ;; it works, we go to the next stage.

		     (cond ((not (all-equal? GkSkels))
			    (if *sgcd-wallp* (pp '(GkSkels not all the same)))
			    (stagelp k g rargs (fix:+ stage-fail-count 1)))
			   ((not (fix:<= nGkTerms maxGkTerms))
			    (if *sgcd-wallp* (pp '(Too many GkTerms)))
			    (restart (fix:+ restart-count 1)))
			   (else
			    (lu-decompose
			     (matrix-by-row-list
			      (map (lambda (arguments)
				     (map (lambda (exponents)
					    (apply *
						   (map expt arguments exponents)))
					  skeleton))
				   trial-arglists))
			     (lambda (matrix permutation sign)
			       (let* ((xk+1s
				       (make-interpolation-args maxGkTerms))
				      (coeffs
				       (map (lambda (xk+1)
					      (let ((values
						     (map (lambda (Gk)
							    (sparse-evaluate
							     Gk (list xk+1)))
							  Gks)))
						(vector->list
						 (lu-backsubstitute matrix permutation
							    (list->vector values)))))
					    xk+1s)))
				 (if *sgcd-wallp*
				     (pp `(after-lu (xk+1s ,xk+1s) (coeffs ,coeffs))))
				 (let clp ((css (list-transpose coeffs)) (cps '()))
				   (if *sgcd-wallp* (pp `(clp (css ,css) (cps ,cps))))
				   (if (null? css)
				       (let ((gk (expand-poly g (reverse! cps))))
					 (if *sgcd-wallp* (pp `(gk ,gk)))
					 (if (and (sparse-divisible? Pk gk)
						  (sparse-divisible? Qk gk))
					     (begin (if *sgcd-wallp* (pp '(divide won)))
						    (stagelp (fix:+ k 1) gk (cdr rargs) 0))
					     (begin (if *sgcd-wallp* (pp '(divide lost)))
						    (stagelp k g rargs
							     (fix:+ stage-fail-count 1))
						    ;;(restart (fix:+ restart-count 1))
						    )))
				       (univariate-interpolate-values xk+1s (car css)
				         (lambda (cp) (clp (cdr css) (cons cp cps)))
					 (lambda ()
					   (if *sgcd-wallp* (pp '(interpolation failed)))
					   (stagelp k g rargs (fix:+ stage-fail-count 1))
					   ;;(restart (fix:+ restart-count 1))
					   ))))))
			     (lambda (x)
			       (if *sgcd-wallp* (pp `(singular)))
			       (stagelp k g rargs (fix:+ stage-fail-count 1))
			       ;;(restart (fix:+ restart-count 1))
			       ))))))))))))

;;; This starts out with small primes and works its way by requiring a
;;; restart if necessary.

(define *interpolate-primes-stream* '())

(define (reset-interpolation-args! ds max-c-p max-c-q)
  (set! *interpolate-primes-stream*
	(stream-tail prime-numbers-stream (apply max ds)))
  'done)

(define (make-interpolation-args k)
  (let lp ((i 0) (s *interpolate-primes-stream*) (args '()))
    (if (fix:= i k)
	(begin (set! *interpolate-primes-stream* s)
	       args)
	(lp (fix:+ i 1) (tail s) (cons (head s) args)))))

  
                                                                      
                                                                      
                                                                      
                    

                                                      
                                
                                        
        

                                         
                                    
                      
                                     
                 
  
  
                                                                    
                                                                
               

                                                      
        

                                

                     
                                             
                 
                                              

                                   
                                      

                             
                                                         
  

  
                                                                     
                                                                         
                  

                                 

                                                      
                                  

                                   
                              
                   
     
                                                     
                                     
                                        
                                        
                                        
                                            
                                                   
  

  
                                     

                                                      
                                    
        

                                   
                              
                   
     
                                                           
                     
                                        
                                           
                                                   
  

(define (sparse-univariate-gcd u v)		;Euclid's Algorithm is OK here.
  (define (pgcd ppu ppv)
    (if *ugcd-wallp* (pp `((ppu: ,ppu) (ppv: ,ppv))))
    (cond ((null? ppv) ppu)		;v=0      => u
	  ((sparse-constant? ppv)	;deg(v)=0 => 1
	   sparse-univariate-one)
	  (else
	   (pgcd ppv
		 (sparse-univariate-primitive-part
		  (sparse-univariate-pseudo-remainder ppu ppv))))))
  (cond ((null? u) v)
	((null? v) u)
	((sparse-constant? u)
	 (sparse-univariate-constant
	  (base/gcd (sparse-coefficient (car u))
		    (sparse-base-content v))))
	((sparse-constant? v)
	 (sparse-univariate-constant
	  (base/gcd (sparse-base-content u)
		    (sparse-coefficient (car v)))))
	(else
	 (let ((uc (sparse-base-content u))
	       (vc (sparse-base-content v)))
	   (let ((ans
		  (if (= uc 1)
		      (if (= vc 1)
			  (pgcd u v)
			  (pgcd u (sparse-univariate-normalize v vc)))
		      (if (= vc 1)
			  (pgcd (sparse-univariate-normalize u uc) v)
			  (let ((c (base/gcd uc vc)))
			    (if (= c 1)
				(pgcd (sparse-univariate-normalize u uc)
				      (sparse-univariate-normalize v vc))
				(sparse-univariate-scale
				 (pgcd (sparse-univariate-normalize u uc)
				       (sparse-univariate-normalize v vc))
				 c)))))))

	     (let ((ans (sparse-abs ans)))
	       (if *ugcd-testing*
		   (assert (and (sparse-divisible? u ans)
				(sparse-divisible? v ans))))
	       ans))))))

(define *ugcd-wallp* #f)
(define *ugcd-testing* #f)

(define (sparse-base-content poly)
  (let lp ((p (cdr poly)) (ans (sparse-coefficient (car poly))))
    (cond ((null? p) ans)
	  ((= ans 1) 1)
	  (else
	   (lp (cdr p)
	       (base/gcd (sparse-coefficient (car p)) ans))))))

(define (sparse-univariate-primitive-part poly)
  (if (null? poly)
      '()
      (sparse-univariate-normalize poly (sparse-base-content poly))))

(define (sparse-univariate-pseudo-remainder u v)
  (let ((cvn	                               ;leading coefficient of v
	 (sparse-coefficient (car v)))
	(n                                     ;degree v
	 (car (sparse-exponents (car v)))))
    (let lp ((u u) )
      (if (null? u)
	  '()
	  (let ((cum                           ;leading coefficient of u
		 (sparse-coefficient (car u)))
		(m			       ;degree u
		 (car (sparse-exponents (car u)))))
	    (if (< m n)
		u
		(lp (sparse-add (sparse-univariate-scale u cvn)
				(sparse-multiply-term
				 (sparse-term (list (- m n)) (- cum))
				 v)))))))))

(define (sparse-univariate-constant coeff)
  (list (sparse-term '(0) coeff)))

(define sparse-univariate-one
  (sparse-univariate-constant 1))

(define (sparse-univariate-scale p c)
  (map (lambda (term)
	 (sparse-term (sparse-exponents term)
		      (* c (sparse-coefficient term))))
       p))

(define (sparse-univariate-normalize p c)
  (map (lambda (term)
	 (sparse-term (sparse-exponents term)
		      (/ (sparse-coefficient term) c)))
       p))

  
                
                      
                                                                            
                                                         

                                                                                  
                                                               
                                                              
                                          
                                         
                                             
                                            
                                     
                                    
                    
                   
  

(define (sparse-gcd-test n-trials arity max-order max-coeff max-terms)
  (define (random-sign)
    (if (= (random 2) 0) 1 -1))
  (define (random-monomial)
    (sparse-term (generate-list arity
				(lambda (_)
				  (random (+ max-order 1))))
		 (* (random-sign)
		    (+ (random max-coeff) 1))))
  (define (random-polynomial)
    (reduce sparse-add '()
	    (map list 
		 (generate-list max-terms
				(lambda (_) (random-monomial))))))
  (fluid-let ((*heuristic-sparse-gcd-enabled* #f))
    (let loop ((i 0))
      (if (> i n-trials)
	  #t
	  (let ((A (random-polynomial))
		(B (random-polynomial))
		(C (random-polynomial)))
	    (let ((A (sparse-abs (sparse-normalize A (sparse-content A)))))
	      (let ((AB (sparse-multiply A B))
		    (AC (sparse-multiply A C))
		    (gBC (sparse-gcd B C)))
		(let* ((AgBC (sparse-multiply A gBC))
		       (gABAC (sparse-gcd AB AC)))
		  (cond ((or (not (sparse-divisible? B gBC))
			     (not (sparse-divisible? C gBC)))
			 (pp `(gcd-failed1 ,i ,B ,C ,gBC))
			 (error "bad")
			 #f)
			((or (not (sparse-divisible? AB gABAC))
			     (not (sparse-divisible? AC gABAC)))
			 (pp `(gcd-failed2 ,i ,AB ,AC ,gABAC))
			 (error "bad")
			 #f)
			((not (simple:equal? AgBC gABAC))
			 (pp (list 'not-gcd i A B C AB AC gBC AgBC gABAC))
			 #f)
			(else (loop (fix:+ i 1))))))))))))


  
                                        

                        
                                                  
                                           
                                            
                                                  
                                                       
                             
                                                             
                                                  
                          
                                                         
                                    

          
                        

          
                                    

          
                              

                                            
                                               
          


          
                                   
               
                

          
                 
                          
                 
         

          
                                 
                        
               
                 
          

                                            
                                                
          

          
                     
                  
                       
                 

          
               
                  
                     
               
                       

          
               
                 
        
          

                                            
                                                
          


          
                     
                     
                     
               
                       

          
                           
                        
                  
               
                    

          
                        
                     
               
                        
                    

                                            
                                                   
          

          
                                       
                        
                              
                                 
                                

          
                        
                           
                           
                        
         

          
                           
                  
                     
               
                          

                                            
                                                   
          


          
                                 
                                       
                        
                                    
                          

          
                                 
                           
                        
                                 
                          

          
                                 
                        
                              
                              
                          

                                            
                                                   
          

          
                                    
                                 
                           
                           
                       

          
                                       
                        
                           
                                   

          
                              
                                       
                     
                              
                                


                                            
                                                   
          


          
                                 
                                             
                                    
                                             
                       

          
                                             
                           
                                                
                                       
                                   

          
                                 
                                       
                                    
                                       
                             

                                            
                                                   
          

           
                                         
                                         
                                       
                                    
                                   

           
                                               
                                            
                                                    
                                              
                                       

           
                                                        
                             
                                                 
                            
                                      
 
                                               
                                                      
          

                                                  

            
                                           
                                           
                                         
                                      
                                   
         

            
                                                 
                                              
                                                       
                                                 
                                        
          

            
                                                           
                                
                                                    
                               
                                       
          

                                                  
                                                     
          
  

  
                                          
                                     
                                      
                                                
                                                

                                         
                                      
                                
                                          
                                            
                                     
                                      
                                                
                                                
                                           

                                              
                         
                                      
                                                
                                                          
                                                     
                                                                         
                                    
                                       
                                           
                                    
                                  
                                                 
                                                      
            
           
                                        
                                            
                                    
                            
                                                 
                                                      
                
                     
          

                                                              

  
                             
                                                                

                                  

                          
             

                           
           

                                     
         

                                     
          
  
  