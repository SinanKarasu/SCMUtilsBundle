                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Finds roots of function f in domain from x1 to x2.
;;;   From Numerical Recipes, 2nd Edition, Press, et.al.

;; [scmutils-lispkit] stripped MIT declare form

;;; Given a real continuous function f of one real variable, two
;;; distinct argument values x1 and x2 satisfying f(x1) X f(x2) <= 0,
;;; a positive tolerance tol, and a maximum number of iterations,
;;; itmax.

;;; To produce a list.  The first element is true if the algorithm
;;; converged to a root, the second is the root, and the third is the
;;; number of iterations required.  The number of function evaluations
;;; is always two more than the number of iterations.

(define-optionals* (zbrent f x1 x2 (tol scmutils:default-object) (itmax scmutils:default-object))
  (if (default-object? tol) (set! tol 0))
  (if (default-object? itmax) (set! itmax 100))
  (let ((fa (f x1)) (fb (f x2)))
    (if (or (and (> fa 0) (> fb 0)) (and (< fa 0) (< fb 0)))
	(error "Root must be bracketed in zbrent" x1 x2))
    (let lp ((iter 0) (a x1) (fa fa)
		      (b x2) (fb fb)
		      (c x1)  (fc fa)
		      (d (- x2 x1)) (e (- x2 x1)))
      (cond ((fix:= iter itmax)
	     (list #f b iter))
	    ((or (and (> fb 0) (> fc 0))
		 (and (< fb 0) (< fc 0)))
	     (let ((u (- b a)))
	       (lp iter a fa b fb a fa u u)))
	    ((< (abs fc) (abs fb))
	     (lp iter b fb c fc a fa d e))
	    (else
	     (let ((tol1
		    (+ (* *machine-epsilon* (abs b))
		       (/ tol 2.0)))
		   (xm (/ (- c b) 2.0)))
	       (define (next1 p q)
		 (let ((p (abs p))
		       (q (if (> p 0.0) (- q) q)))
		   (let ((min1 (- (* 3.0 xm q) (abs (* tol1 q))))
			 (min2 (abs (* e q))))
		     (if (< (* 2.0 p) (min min1 min2))
			 (next2 d (/ p q))
			 (next2 d xm)))))
	       (define (next2 e d)
		 (let ((nb
			(if (> (abs d) tol1)
			    (+ b d)
			    (+ b
			       (if (> xm 0.0)
				   (abs tol1)
				   (- (abs tol1)))))))
		   (lp (fix:+ iter 1) b fb nb (f nb) c fc d e)))
	       (cond ((or (<= (abs xm) tol1) (= fb 0.0))
		      (list #t b iter))
		     ((and (>= (abs e) tol1) (> (abs fa) (abs fb)))
		      (let ((s (/ fb fa)))
			(if (= a c)
			    (next1 (* 2.0 xm s) (- 1.0 s))
			    (let ((q (/ fa fc)) (r (/ fb fc)))
			      (next1 (* s
					(- (* 2.0 xm q (- q r))
					   (* (- b a) (- r 1.0))))
				     (* (- q 1.0)
					(- r 1.0)
					(- s 1.0)))))))
		     (else
		      (next2 d xm)))))))))

  
                         
                     
                          
                
                          
  

  
      
                   
          
                     
                               
                     
         
        
         
                              
                                      

      
              
                   
          
                     
                               
                                                       
        
        
         
                              
                                      

      
               
                   
          
                     
                               
                                                             
        
        
         
                              
                                         

      
              
                   
          
                     
                               
                                  
        
        
         
                              
                                      


      
               
              
                 
                   
          
                     
                               
                              
         
        
         
                              
                                        


      
              
                   
          
                     
                               
                
          
        
         
                              
                                               


      
              
                   
          
                     
                               
                
          
        
         
                              
                                               

      
               
                   
          
                     
                               
                
          
        
         
                              
                                              


                      
                               
         
              
                   
                             
      
      
        
        
              

                
                 
  
                    
                 
                  
                 
                 
                 
                 
                 
                 
                  
                  
                  
                 
                                    
  