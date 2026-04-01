                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define Gamma-bar (lambda (f) (lambda (local)
  ((f (osculating-path local)) (time local)))))

;;; An alternative method allows taking derivatives in the
;;; construction of the Lagrangian.

(define osculating-path (lambda (state0) (lambda (t)
  (let ((t0 (time state0))
	(q0 (coordinate state0))
	(k (vector-length state0)))
    (let ((dt (- t t0)))
      (let loop ((n 2) (sum q0) (dt^n/n! dt))
	(if (fix:= n k)
	    sum
	    (loop (+ n 1)
		  (+ sum (* (vector-ref state0 n) dt^n/n!))
		  (/ (* dt^n/n! dt) n)))))))))

;;; "total time derivative"

  
                        
                        
                              
                         
  

  
                                
                                  
                          
                                        
                                    
  

(define (Dt-procedure F)
  (define (DtF state)
    (let ((n (vector-length state)))
      (define (DF-on-path q)
	(D (compose F (Gamma q (- n 1)))))
      ((Gamma-bar DF-on-path) state)))
  DtF)

(define Dt
  (make-operator Dt-procedure 'Dt))

  
                 
     
                  
                           
                           
                    
                                   
                         


                 
                                               
                       
 

                 
                         
                                   
                       
                              

                                               

                 
                                          
                      

                 
                                                       
                                                        
                                                        
                                                        
                                                        
                                                
  

(define (Euler-Lagrange-operator Lagrangian)
  (- (Dt ((partial 2) Lagrangian))
     (compose ((partial 1) Lagrangian) trim-last-argument)))

(define (trim-last-argument local)
  (apply up (except-last-pair (vector->list (up->vector local)))))

(define LE Euler-Lagrange-operator)
(define Lagrange-equations-operator LE)
 
;;; Given a local tuple, produces a finite state.

  
                            
                                    
                                        

                 
                         
                    
                   

                 
                         
                                    
                          
                           


                 
                                                       
     
                                                                         
                                                                         
                                                                         
                                                                         
                                                         
                                                                 
                                                                         
                                                                         
                                                                         
                                                                         
                                                         
                                                                  


                                                                      
                                    

                 
                         
                       
                   

                                                  
                           

                 
                         
                 
                                                   
         

                 
                                                 
        
                  
                        
                                 
                                                            
                                                           

                 
                                                          
          
                                            
                                 
        
      
     
                                       
                            
                  
                                       
                                               
  

(define (clip-state n)
  (lambda (u)
    (vector-head u n)))

(define (clip state)
  (vector-head state
	       (- (vector-length state)
		  1)))


(define generalized-LE (lambda (Lagrangian) (lambda (state)
  (let ((m (s:length state)))
    (assert (and (fix:> m 3) (even? m))
	    "Incorrect state size for Lagrange Equations")
    (let lp ((i (quotient m 2)) (state state))
      (if (fix:= i 0)
	  0
	  (- (((expt Dt (fix:- i 1))
	       ((partial i) Lagrangian))
	      state)
	     (lp (fix:- i 1) (clip state)))))))))

  
                                
                              
                          
                                            

                 
                                     
                          
                   


                    
                                                          
                       
                                                   
                                                   
                                             
                                       


                    
                                                               
                             
                                                                            
                                                                       
                                                                       
                                                                            
                                                                       
                                                                            
                                                                     
                                                     
                                                        
                                                                     
                                                     
                                                                     
                                                        
                                                             
                                                      
                                  
  
