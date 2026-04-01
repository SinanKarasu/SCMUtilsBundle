                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Split a polynomial into factors of various multiplicities.
;;;    Original code by Mira Wilczek, June 2002.
;;;    Redone by GJS, January 2011.

(define (gcd-Dp p)
  ;; Compute the gcd of the all the partial derivatives of p
  (let ((n (poly:arity p)))
    (if (fix:= n 0)
	poly:one
	(let lp ((i 1) (ans (poly:partial-derivative p (list 0))))
	  (if (or (fix:= i n) (poly:one? ans))
	      ans
	      (lp (fix:+ i 1)
		  (poly:gcd (poly:partial-derivative p (list i))
			    ans)))))))
    

(define (split-polynomial p)
  (define (answer tracker const)
    (if (number? (car tracker))
	(cons (car tracker)
	      (cdr (reverse! (cons poly:one (cdr tracker)))))
	(cons const (cdr (reverse! tracker)))))
  (let lp ((m poly:zero) (h p) (tracker '()) (old-s p) (old-m poly:one) )
    (if (poly:one? m)
	(answer tracker h)
	(let* ((gg  (gcd-Dp h))
	       (new-s (poly:quotient h (poly:gcd h gg)))
	       (new-m (poly:gcd gg new-s))
	       (facts (poly:quotient old-s new-s))
	       ;; facts gets all the factors that were completely
	       ;; removed last step, i.e. all those that were to
	       ;; the 1 or 2 power.  The first loop through will
	       ;; get a totally wrong facts, but its gcd with the
	       ;; initial old-m=1 will be 1, so it won't result in
	       ;; incorrect doublefacts or singlefacts.

	       (doublefacts (poly:gcd facts old-m))
	       ;; doublefacts gets all the factors which were to 
	       ;; the power x>1, x<=2, (ergo x=2), in the last step.

	       (singlefacts (poly:quotient new-s new-m))
	       ;; takes out p = all factors only to the 1st power.
	       )
	  (lp new-m
	      ;; the followinghas all factors to the 1 or 2 power
	      ;; completely removed, others now to the power-2.
	      (poly:quotient h (poly:* new-m new-s))
	      ;; tracker of the form
	      ;;   h(vi) = (* (exponent (list-ref tracker k) k))
	      (cons singlefacts (cons doublefacts tracker))
	      new-s
	      new-m)))))

;;; Reconstruction

(define (actual-factors factors)
  (filter (lambda (f)
	    (or (not (number? f))
		(not (= f 1))))
	  (cons (car factors)
		(map (lambda (f n)
		       (symb:expt f (fix:+ n 1)))
		     (cdr factors)
		     (iota (fix:- (length factors) 1))))))

(define (split-polynomial->expression P)
  (let ((factors (factor-polynomial-expression P)))
    (cons '* (actual-factors factors))))

(define (factor-polynomial-expression P)
  (pcf:expression-> (expression P)
		     (lambda (p v)
		       (map (lambda (factor)
			      (g:simplify (pcf:->expression factor v)))
			    (split-polynomial p)))))

                         
                                 
                                              
                                                    

                                 
                                              
                                    

                                                      
                              

                                                                      
                                

                                                                        
                                
  

;;; Recursive generalization

(define (pcf:->factors p v)
  (let ((factors (map (lambda (factor)
			(pcf:->expression factor v))
		      (split-polynomial p))))
    (let ((ff (actual-factors factors)))
      (cond ((null? ff) 1)
	    ((null? (cdr ff)) (car ff))
	    (else
	     (cons '*
		   (let lp ((args ff))
		     (cond ((null? args) '())
			   ((product? (car args))
			    (append (operands (car args))
				    (lp (cdr args))))
			   (else
			    (cons (car args)
				  (lp (cdr args))))))))))))


(define poly:factor-analyzer
  (make-analyzer pcf:->factors
		 pcf:expression->
		 pcf:operators-known))

(define poly:factor
  (default-simplifier poly:factor-analyzer))


  
                 
                      
                                              
               
                  
                          
                                

              
                    
                
                                                                                 
       
                
                                                                                          
        
                
                                                                                          
        
       
                                                                                          
                                                                                       


                            
     
                                                       
                                                               
  

;;; Take perfect squares out of square roots.

  
                           
                                     
                     
                    
                                
                        
                            
                       
       
                             
                                                         
                                               
                          
                        
                
                  
                       
                                        
                             
                                                
                                           
                    
                                         
                                    
                               
                                            
                        
                          
                         
            
                         
                                
                
                    
  

;;; Bug fixed here -- GJS

(define (root-out-squares expression)
  (define (walk expr)
    (if (pair? expr)
	(if (eq? (operator expr) 'sqrt)
	    (process-sqrt expr)
	    (cons (walk (car expr))
		  (walk (cdr expr))))
	expr))
  (define (process-sqrt expr)
    (let ((fact-exp (poly:factor (car (operands expr)))))
      (let lp ((factors (if (product? fact-exp)
			    (operands fact-exp)
			    (list fact-exp)))
	       (odds 1)
	       (evens 1))
	(cond ((null? factors)
               (if (not (and (number? evens) (= evens 1)))
                   (assume! `(non-negative? ,evens) 'root-out-squares))
	       (symb:* (symb:sqrt odds) evens))
	      ((expt? (car factors))
	       (let ((b (car (operands (car factors))))
		     (e (cadr (operands (car factors)))))
		 (if (and (exact-integer? e) (even? e))
		     (lp (cdr factors)
			 odds
			 (let ((power (quotient e 2)))
			   (cond ((fix:> power 1)
				  (symb:* evens (symb:expt b power)))
				 ((fix:= power 1)
				  (symb:* evens b))
				 (else evens))))
		     (lp (cdr factors)
			 (symb:* (car factors) odds)
			 evens))))
	      (else
	       (lp (cdr factors)
		   (symb:* (car factors) odds)
		   evens))))))
  (walk expression))

  
                     
                                                     
                                                                                


   
                  
           
               
                
                      
                                      
                               
                       
               
                          
                  
        
                
                      
                                      
                               
                       
                          
               
                  
                      
                                      
                               
                       
           
                                             
                                         
               
                            
                            
        
       
                      
                                      
                               
                       
               
                           
        
       
                      
                                      
                               
                       
               
                           
        
       
                      
                                      
                               
                       
                          
                   

                                           
  
