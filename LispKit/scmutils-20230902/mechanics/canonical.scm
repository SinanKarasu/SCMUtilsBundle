                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define (canonical? C H Hprime)
  (- (compose (Hamiltonian->state-derivative H) C)
     (* (D C) (Hamiltonian->state-derivative Hprime))))

(define (compositional-canonical? C H)
  (canonical? C H (compose H C)))

  
         
                                        
                                            
        
                                
                                     
                                  
  


(define (J-func DHs)
  (assert (compatible-H-state? DHs))
  (up 0 (ref DHs 2) (- (ref DHs 1))))

(define (T-func s)
  (up 1
      (zero-like (coordinates s))
      (zero-like (momenta s))))

(define (canonical-H? C H)
  (- (compose (D-phase-space H) C)
     (* (D C) 
	(D-phase-space (compose H C)))))

(define (canonical-K? C K)
  (- (compose T-func C)
     (* (D C) 
	(+ T-func (D-phase-space K)))))


(define (linear-function->multiplier F argument)
  ((D F) argument))

(define Phi (lambda (A) (lambda (v) (* A v))))

(define Phi* (lambda (A) (lambda (w) (* w A))))


(define time-independent-canonical? (lambda (C) (lambda (s)
  ((- J-func
      (compose (Phi ((D C) s)) 
               J-func
               (Phi* ((D C) s))))
   (compatible-shape s)))))

  
                 
                                            
        
                                
                                     
                          


                              

                                          
                         
                                   
                       
                               
                           
                     

                 
                                                         
                     
                                                            
  

;;; One particularly useful canonical transform is the 
;;;  Poincare transform, which is good for simplifying 
;;;  oscillators.

(define polar-canonical (lambda (alpha) (lambda (Istate)
  (let ((t (time Istate))
        (theta (coordinate Istate))
        (I (momentum Istate)))
    (let ((x (* (sqrt (/ (* 2 I) alpha)) (sin theta)))
	  (p_x (* (sqrt (* 2 alpha I)) (cos theta))))
      (up t x p_x))))))

(define polar-canonical-inverse (lambda (alpha) (lambda (s)
  (let ((t (time s))
	(x (coordinate s))
	(p (momentum s)))
    (let ((I (/ (+ (* alpha (square x))
		   (/ (square p) alpha))
		2)))
      (let ((theta (atan (/ x (sqrt (/ (* 2 I) alpha)))
			 (/ p (sqrt (* 2 I alpha))))))
	(up t theta I)))))))

  
   
                                           
                             
                 
          

                 
                                                        
                 
          
  

  
                      
                          
                         
                        
         
                                                  
                                                 

               
         
                              
                                  

                 
                                    
           
                          

                       
                          
                         
                        
         
                            
                                   

                 
                                     
           
                          
  

(define two-particle-center-of-mass (lambda (m0 m1) (lambda (H-state)
  (let ((q (coordinate H-state)))
    (let ((x0 (ref q 0))
	  (x1 (ref q 1)))
      (coordinate-tuple (/ (+ (* m0 x0) (* m1 x1)) (+ m0 m1))
			(- x1 x0)))))))

(define two-particle-center-of-mass-canonical (lambda (m0 m1) (lambda (state)
  (let ((x (coordinate state))
	(p (momentum state)))
    (let ((x0 (ref x 0))
	  (x1 (ref x 1))
	  (p0 (ref p 0))
	  (p1 (ref p 1)))
      (up (time state)
          (coordinate-tuple
           (/ (+ (* m0 x0) (* m1 x1)) (+ m0 m1))
           (- x1 x0))
          (momentum-tuple
           (+ p0 p1)
           (/ (- (* m0 p1) (* m1 p0))
              (+ m0 m1)))))))))
  
               
        
                       
                                   
                                    
                     
                                     
                                        

                                                              
                                                                  
                                                          

                 
                              
                                                   
           
                                                          
  

(define multiplicative-transpose (lambda (s) (lambda (A)
  (linear-function->multiplier (transpose-function A) s))))

(define transpose-function (lambda (A) (lambda (p) (* p A))))

  
             
                                     

                   
                                            

                                                               
                                                           


                                                               
                                                           

                                                                          
                    
                       
                                                           

                           
                          
                                                                    
                       
                                                           
  

  
                                           
                                  
                                                      
           
              
         
                                                       

                 
                                            
        
                                
                                     
                          


                              

                                          
                         
                                   
                       
                               
                           
                     

                 
                                                         
                     
                                                         

                 
                                                        
                 
                                     
  

  
                      
                          
                         
                        
         
                                                  
                                                 

               
         
                              
                                  

                 
                                    
           
                          

                       
                          
                         
                        
         
                            
                                   

                 
                                     
           
                          
  

  
                         
                              
                      
                        
                 
                 
                  
          
                   
                                                              
              
                                
                                   
                    

               
        
                       
                                   
                                    
                     
                                     
                                        

                 
                                                     
                                                          

  
