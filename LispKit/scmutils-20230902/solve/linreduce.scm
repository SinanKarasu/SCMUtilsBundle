                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; System solver based entirely on functions.

;;; We require the zeros of a function F:R^n --> R^m.
;;;  In general, there is a k-parameter family of solutions, 
;;;  S:R^k --> R^n, such that for all x in R^k, F(S(x)) = 0.
;;;  If the equations cannot be completely solved, there are
;;;  residuals.  These are functions of k variables.  If the 
;;;  equations are contradictory, we want to know it.  
;;;  However, this is hard if the residual is parametric.

;;; SOLVE takes three required arguments and two optional 
;;;  continuations.  If the optional continuations are not 
;;;  provided, defaults are used.
;;;  (lambda (F N M #!optional WIN LOSE) ...)

;;;   F: A vector-valued function of a vector.
;;;   N: the dimension of the domain of F.
;;;   M: the dimension of the range of F.

;;;   WIN: a continuation with two arguments called when a 
;;;     solution is found.  The default requires that NUM-PARAMS=0
;;;     (else it reports an error) and if OK, it returns the
;;;     value of (SOLUTIONS #()) -- not the procedure SOLUTIONS.
;;;       (lambda (num-params solutions) ... )
;;;        NUM-PARAMS:
;;;          the number of free parameters that generate the
;;;          solution space.
;;;        SOLUTIONS:
;;;          a procedure that when applied to a vector of length
;;;          NUM-PARAMS, generates a vector V in the partial
;;;          solution space.

;;;   LOSE: a continuation with four arguments called when the
;;;     equations cannot be solved (or if a contradiction is discovered)
;;;       (lambda (residual n m ifwin) ...)
;;;        RESIDUAL:
;;;          the offending residual function of a parameter vector 
;;;          that could not be solved.  The domain of the residual
;;;          has dimension N and the range has dimension M.
;;;        N: the dimension of the domain of the residual.
;;;        M: the number of unsolved residual equations.
;;;        IFWIN:  If the LOSE procedure can obtain a solution to the
;;;          offending kernel problem, it may call the continuation
;;;          IFWIN as above.  This continues the solution process.

;;;     Note that an appaent contradiction may just be a constraint on
;;;     the literals in the residual function that force it to be zero.

  
                                                         
                   

             
                            
                      
                               
                         

                               
                                              
                                                
                 

   
                                  

                                                 
                                           

                
                   

                       
                    
              


                          

             
                   

                                                           
             
                            
                     
                      
                                    
                                      

                               

   
                                  

                                                                 
                                                                
                                     
                            
                                               

                                                             
                        
                                                  

                                                                
                                        
              

                                                          
              
                            
                     
                      
                                    
                                        
                                      

                              
        
             
                                                                               

                                                                          


                                                                     
                                                                      
                                                                  

                         
                          
                                                         
                             
               
                                                             
                                                                  

                                           
                                                               
                                                            

                        
  

  
                                                                    
                                                                     
                                                              

                                                                   
                                                                   
                                                                    
                     

                   
                           
                                             
                                        
                
        
                         
                         
       
                         
                                       
                                          
                                       
                                           


                          

                   
                       
                           

                               
                             
                             

                                  
                                
                                

                                 
                               
                                
                                     
                                                       
                                                          
                
        
                
                              
       
                                      
                 
                                                                     
                                                                      
  

;;; The definitions start here.

(define-optionals* (solve F n m (win scmutils:default-object) (lose scmutils:default-object))
  (let ((win (if (default-object? win) default-win win))
	(lose (if (default-object? lose) default-lose lose)))		 
    (affine-reduce F n m win lose)))


;;; PARTIAL-SOLVE is built on SOLVE.

(define-optionals* (partial-solve f arity-list m (win scmutils:default-object) (lose scmutils:default-object) (flag scmutils:default-object))
  (let ((flag (if (default-object? flag) '? flag))
	(win (if (default-object? win) default-win win))
	(lose (if (default-object? lose) default-lose lose)))
    (lambda args
      (let ((n-1 (list-index-of flag args)))
	(solve (lambda (y)
		 (apply f (list-with-substituted-coord args n-1 y)))
	       (list-ref arity-list n-1)
	       m
	       win
	       lose)))))


;;; The default continuations are as follows

;;; Useful for generating parameter names

(define (make-parameters n)
  (generate-vector n
    (lambda (i)
      (string->symbol (string-append "p" (number->string i))))))

(define (default-win n S)
  (S (make-parameters n)))

(define (default-lose resid n m ifwin)
  (list 'Solve-lost (resid (make-parameters n))))

;;; AFFINE-REDUCE uses elimination, but on functions!

;;;   F: A vector-valued function of a vector.
;;;   n: the dimension of the domain of F.
;;;   m: the dimension of the range of F.

(define (affine-reduce F n m win lose)
  ;; win = (lambda (k S) ...)
  ;; lose = (lambda (F n m win) ...)
  (define (alp F n m cont)
    ;; cont = (lambda (k S r residuals) ...)
    (define (got-part nnn nnF nnm S)
      (alp nnF nnn nnm
	   (lambda (nnnn nS nnnm nnnF)
	     (cont nnnn (compose S nS)
		   nnnm (compose nnnF nS)))))
    (define (cannot-solve resid n m)	; I cannot solve this part
      (lose resid n m got-part))	; can lose win for me?
    (cond ((fix:= m 0)			; no more constraints
	   (cont n identity
		 m (no-constraints n)))
	  ((fix:= n 0)			; no more unknowns
	   (cond ((fix:= m 0)		; maybe over constrained?
		  (cont 0 identity m F));  no problem
		 ((all-tiny? (F #()))	; residuals OK?
		  (cont 0 identity
			0 (no-constraints 0)))
		 (else 
		  (lose F 0 m got-part))))
	  (else
	   (affine-classify F n m
	     (lambda (nF nn nm j i)
	       (affine-isolate nF nn nm j i got-part))
	     (lambda ()			; all are tautologies
	       (cont n identity
		     0 (no-constraints n)))
	     cannot-solve))))
  (clear-big!)				; kludge, see end!
  (alp F n m
       (lambda (k S m nF)
	 (if (not (fix:= m 0)) (error "Gack!"))
	 (win k S))))


;;; Given such an F, n, m affine-isolate performs one step of this
;;; process by pivoting on variable x_j in equation F_i.
;;; We return n, k, m, new-m, S to the continuation supplied.

(define (affine-isolate F n m j i cont)
  (assert (fix:< j n))
  (assert (fix:< i m))
  (let* ((F_i (compose (select-component i m) F))
	 (K_ij (compose F_i (with-fixed-component j n zero-function)))
	 (x_j
	  (/ K_ij
	     (- K_ij
		(compose F_i (with-fixed-component j n one-function))))) 
	 (S (with-fixed-component j n x_j))
	 (nF (compose (except-component i m) F S)))
    (cont (fix:- n 1) nF (fix:- m 1) S)))

;;; Given an F:R^n --> R^m, to check for contradictions, discard
;;; tautologies, and to choose an appropriate pivot.  FOUND-PIVOT
;;; is the normal return continuation.  Others are for the problems
;;; noted by the name of the continuation.

(define (affine-classify F n m found-pivot all-tautologies cannot-solve)
  ;; found-pivot = (lambda (nF nn nm j i) ...)
  (define g (lambda (j) (lambda (u v)			; if g_i linear, can isolate x_j
    (F (vector-with-substituted-coord v j u)))))
  (let ((x1 (gensymbols n)) (x2 (gensymbols n)))
    (let ((fx1 (F x1)) (fx2 (F x2)))
      (let* ((tiny? (lambda (x) (exact-zero? (g:simplify x))))
	     (same? (lambda (x y) (tiny? (g:- x y))))
	     (interesting-equations-mask
	      (map (lambda (f1 f2)
		     (if (same? f1 f2)	; a constant?
			 (if (tiny? f1)	;  a tautology?
			     #f		;   yes -- uninteresting
			     '=><=)	;  a contradiction
			 #t))		; varies with inputs
		   (vector->list fx1)
		   (vector->list fx2))))
	(let ((interesting (select-from interesting-equations-mask))
	      (nm (reduce fix:+ 0
			  (map (lambda (x) (if (eq? x #t) 1 0))
			       interesting-equations-mask))))
	  (cond ((memq '=><= interesting-equations-mask)
		 (cannot-solve (compose interesting F) n nm))
	        ((fix:= nm 0) (all-tautologies))
		(else
		 (let vloop ((j 0))	; try each unknown variable
		   (if (fix:= j n)	; if cannot solve for any one
		       (cannot-solve (compose interesting F) n nm)
		       (let* ((gj (g j))
			      (a1 (gj 0 x1)) (b1 (- (gj 1 x1) a1))
			      (a2 (gj 0 x2)) (b2 (- (gj 1 x2) a2))
			      (c (generate-uninterned-symbol))
			      (lin1 (- (gj c x1) (+ a1 (* c b1))))
			      (lin2 (- (gj c x2) (+ a2 (* c b2))))
			      (lin3 (- b1 b2)))
			 (let eloop	; try each interesting equation
			     ((i 0)
			      (ecount 0)
			      (mask interesting-equations-mask))
			   (cond ((fix:= ecount nm) ; ran out of equations
				  (vloop (fix:+ j 1))) ;try next variable
				 ((not (car mask))
				  (eloop (fix:+ i 1) ecount (cdr mask)))
				 ((and (car mask)
				       (tiny? (vector-ref lin1 i))
				       (tiny? (vector-ref lin2 i))
				       (not (tiny? (vector-ref b1 i)))
				       (tiny? (vector-ref lin3 i)))
				  (found-pivot ; var j is linear in eqn i
				   (compose interesting F)
				   n nm j ecount))
				 (else
				  (eloop (fix:+ i 1)
					 (fix:+ ecount 1)
					 (cdr mask)))))))))))))))

  
                                              

                                                                        
                                              
                                                        
                                              
                                                      
                                    
                                         
                             
                             
                                 
                           
                                      
                                  
                                    
                                 
                              
                       
                          
                                                             
                          
                                          
                                        
                                                 
                                               
                                         
       
                                                 
                                                  
                                                    
                          
                                             
                                             
                              
                                             
                                             
                          
                                              
              
                   
                                           
                                                     
                                             
                      
                                            
                     
                                      
                                      
                                          
                                       
                                             
                              
                      
          
                        
                      
                              
  

  
                    
                                                               

              
                            
                     
                      
                                    
                                   
                                   
                                

                         
                                                   

                      
                                                          
                  


                                              

              
                            
                     
                      
                                    
                                   
                                   
                              


              
                             

                                                                        


                               

              
                            
                     
                      
                         
                  
                                           

              
                 

                         
                

              
                            
                     
                      
                                     
                     


                         
                                          

                                                   
              


              
                            
                     
                      
                                     
                     

                         
                                         

                                                 
              
  

;;; Some utilities used in this code.

(define no-constraints (lambda (n) (lambda (v)
  (assert (fix:= (vector-length v) n))
  #())))


(define select-component (lambda (i m) (lambda (v)
  (assert (fix:= (vector-length v) m))
  (assert (and (not (fix:negative? i)) (fix:< i m)))
  (vector-ref v i))))

(define except-component (lambda (j m) (lambda (v)
  (assert (fix:= (vector-length v) m))
  (assert (and (not (fix:negative? j)) (fix:< j m)))
  (generate-vector (fix:- m 1)
		   (lambda (i)
		     (cond ((fix:< i j) (vector-ref v i))
			   (else (vector-ref v (fix:+ i 1)))))))))

(define (with-fixed-component j n val)
  (let ((n-1 (fix:- n 1)))
    (assert (and (not (fix:negative? j)) (fix:< j n)))
    (lambda (v)
      (assert (fix:= (vector-length v) n-1))
      (generate-vector n
		       (lambda (i)
			 (cond ((fix:< i j) (vector-ref v i))
				       ((fix:= i j) (val v))
				       ((fix:> i j) (vector-ref v (fix:- i 1)))))))))


(define (zero-function . x) zero)
(define (one-function . x) one)


(define (select-from mask)
  (define (nf v)
    (list->vector
     (let lp ((l (vector->list v)) (m mask))
       (cond ((null? l) '())
	     ((car m) (cons (car l) (lp (cdr l) (cdr m))))
	     (else (lp (cdr l) (cdr m)))))))
  nf)

(define (gensymbols n)
  (make-initialized-vector n
    (lambda (i)
      (generate-uninterned-symbol 'x))))

(define (random-rational)
  (/ (- (random 20000) 10000)
     (let loop ()
       (let ((d (random 10000)))
	 (if (fix:zero? d)
	     (loop)
	     d)))))

(define (random-vector dimension)
  (generate-vector dimension
		   (lambda (ignore)
		     ignore
		     (random-rational))))


;;; The kludge is hidden here!

(define (find-biggest . vects)
  (let lp ((elts (apply append (map vector->list vects)))
	   (maxnum -1))
    (if (null? elts)
	(begin (set! *kludge:big-number* maxnum)
	       maxnum)
	(let ((x (car elts)))
	  (if (number? x)
	      (lp (cdr elts) (max maxnum (n:magnitude x)))
	      (lp (cdr elts) maxnum))))))

(define (make-same big)
  (let ((tol (n:* *solve-bugger-factor* big)))
    (lambda (x y)
      (if (and (number? x) (number? y))
	  (if (or (inexact? x) (inexact? y))
	      (< (n:magnitude (n:- x y)) tol)
	      (= x y))
	  (an:= x y)))))

(define (make-tiny big)
  (let ((tol (n:* *solve-bugger-factor* big)))
    (lambda (x)
      (if (number? x)
	  (if (inexact? x)
	      (< (n:magnitude x) tol)
	      (zero? x))
	  (an:zero? x)))))

(define (all-tiny? v)
  (for-all? (vector->list v) (make-tiny *kludge:big-number*)))


;;; The kludge!

(define *kludge:big-number* #f)

(define (clear-big!) (set! *kludge:big-number* 0))

(define *solve-bugger-factor* (* 100 *machine-epsilon*))

  
                                                            

                            

                    
                               
                                              
                                       
                                         
                   
         
                                
                                
                                
        
                               
  
                           
                       
                       
                    
                    
                        
                            
                        
                        
                     
                     
                          
                           
                       
                       
                    
                    
                        
                            
                        
                        
                     
                     
                          
                           
                       
                       
                    
                    
                        
                            
                        
                        
                     
                     
                           
  
  
