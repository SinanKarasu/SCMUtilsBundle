                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Chapter 2

;;; Generalized coordinates to angular velocities.

(define (m:antisymmetric? A)
  (m:zero? ((m:elementwise careful-simplify)
	    (matrix+matrix (transpose A) A))))

(define (antisymmetric->column-matrix A)
  (assert (m:antisymmetric? A))
  (column-matrix (matrix-ref A 2 1)
		 (matrix-ref A 0 2)
		 (matrix-ref A 1 0)))

(define (|3vector-components->antisymmetric| v)
  (matrix-by-rows
   (list 0 (- (ref v 2)) (ref v 1))
   (list (ref v 2) 0 (- (ref v 0)))
   (list (- (ref v 1)) (ref v 0) 0)))

  
                               
                                           
                                       
                         
                        
                                  
                                                 
  

;;; Suggested by Jack Wisdom on 30 Sept 2019.
(define M-of-q->omega-of-t (lambda (M-of-q) (lambda (q) (lambda (t)
   (define M-of-t (compose M-of-q q))
   (antisymmetric->column-matrix
    (* ((D M-of-t) t)
       (transpose (M-of-t t))))))))

(define M-of-q->omega-body-of-t (lambda (M-of-q) (lambda (q) (lambda (t)
  (* (transpose (M-of-q (q t)))
     (((M-of-q->omega-of-t M-of-q) q) t))))))

(define (M->omega M-of-q)
  (Gamma-bar (M-of-q->omega-of-t M-of-q)))

(define (M->omega-body M-of-q)
  (Gamma-bar (M-of-q->omega-body-of-t M-of-q)))


;;; Assuming omega-body is on principal axes,
;;; and A, B, C are the principal moments.
;;; Angular velocity to kinetic energy and angular momenta

(define T-body (lambda (A B C) (lambda (omega-body)
  (* 1/2
     (+ (* A (square (ref omega-body 0)))
	(* B (square (ref omega-body 1)))
	(* C (square (ref omega-body 2))))))))

  
                                   
                                         
                           
                             
  

(define L-body (lambda (A B C) (lambda (omega-body)
  (down (* A (ref omega-body 0))
	(* B (ref omega-body 1))
	(* C (ref omega-body 2))))))

(define L-space (lambda (M) (lambda (A B C) (lambda (omega-body)
  (* ((L-body A B C) omega-body)
     (transpose M))))))

;;; Euler Angles

(define (Euler->M angles)
  (let ((theta (ref angles 0))
	(phi (ref angles 1))
	(psi (ref angles 2)))
    (* (rotate-z-matrix phi)
       (* (rotate-x-matrix theta)
	  (rotate-z-matrix psi)))))

(define Euler->omega (lambda (angles-path) (lambda (t)
  (define (M-on-path t)
    (Euler->M (angles-path t)))
  (define (w-cross t)
    (* ((D M-on-path) t)
       (transpose (M-on-path t))))
  (antisymmetric->column-matrix (w-cross t)))))

(define Euler->omega-body (lambda (angles-path) (lambda (t)
  (* (transpose (Euler->M (angles-path t)))
     ((Euler->omega angles-path) t)))))

  
                
                     
                                 
                        
                          
       
               
                                                       
                                    
                                                       
                                       
                                         
                 
  

  
                
                                     
                                
                              
                                
      
               
                                                       
                                    
                                                       
                                       
                                         
                 

                
                          
         
                           
                                       
               
                                                                   
                                                                      
                                          
  

;;; Assuming Euler angles rotate principal axes from reference
;;; orientation.

  
                                       
                              
                                
                           
                         
                                 
                               
                                
                                              
                                                          
                                                 
                                                          
                                                        
                                                   
  

;;; Although this just appears to summarize (M->omega-body Euler->M)
;;;  it is actually essential to prevent intermediate expression
;;;  explosion.

(define (Euler-state->omega-body local)
  (let ((q (coordinate local))
        (qdot (velocity local)))
    (let ((theta (ref q 0))
          (psi (ref q 2))
          (thetadot (ref qdot 0))
          (phidot (ref qdot 1))
          (psidot (ref qdot 2)))
      (let ((omega-a (+ (* thetadot (cos psi))
                        (* phidot (sin theta) (sin psi))))
            (omega-b (+ (* -1 thetadot (sin psi))
                        (* phidot (sin theta) (cos psi))))
            (omega-c (+ (* phidot (cos theta)) psidot)))
        (up omega-a omega-b omega-c)))))

(define T-body-Euler (lambda (A B C) (lambda (local)
  ((T-body A B C)
   (Euler-state->omega-body local)))))

(define T-rigid-body T-body-Euler)


(define L-body-Euler (lambda (A B C) (lambda (local)
  ((L-body A B C)
   (Euler-state->omega-body local)))))

(define Euler-state->L-body L-body-Euler)


                
                                            
                                    
                        
                                             
  

  
                                            
                                    
                                         
                                       
  

(define L-space-Euler (lambda (A B C) (lambda (local)
  (let ((angles (coordinate local)))
    (* ((L-body-Euler A B C) local)
       (transpose (Euler->M angles)))))))

(define Euler-state->L-space L-space-Euler)

  
                      
        
                           
                                      

                
     
                                         
                   
      
                                                       
                                                       
                                                 
                                                    
                                    
                            

                 
                                                                   
                                                                             
      
 

                 
             
                                      
                            
                    
                              
  

(define (relative-error value reference-value)
  (if (zero? reference-value)
      (error "Zero reference value -- RELATIVE-ERROR")
      (/ (- value reference-value) reference-value)))

  
                            
                                                      

                                                
                        
                                  
                                  
                                                            
                                                            
                                                            
                                              


         
                                         
                                              

                  
                                               
                                           

                                 
                     
                 
                       
                                           
                                    
                                
           
                                     
        
          
               
  
                     
                                                                
                                                                   
  

                    
                    
  

  
                
                          
          
                            
                                        
                                                 
                                                 
                                  
                              
                             

                           
                                                    

                 
                                     
                   
                               
                                                       
       
      
                                               
                                                       
  

   
                                                                   
   
                 
                                            
                            
                               
                                  
                                         
                              
               
      
                                                  
                                      
      
                                                  
                                         
                                                        
  

  
                                            
                              
                                
                           
                                 
                               
                                
                 
                                
                                                
                 
                                                       
                                   


                                 
                           
                              
                            
                          


                                                        

                 
                                                   
                                         

                                     
                                              
                          
  

;;; Quaternion representation

(define (quaternion-state->omega-body s)
  (let ((q (coordinates s)) (qdot (velocities s)))
    (let* ((m^2 (dot-product q q)))
      (let ((omega^a 
             (/ (* 2 (dot-product q (* q:i qdot))) m^2))
            (omega^b 
             (/ (* 2 (dot-product q (* q:j qdot))) m^2))
            (omega^c 
             (/ (* 2 (dot-product q (* q:k qdot))) m^2)))
        (up omega^a omega^b omega^c)))))

(define (quaternion-state->omega-space s)
  (define q:a
    (matrix-by-rows (list  0 +1  0  0)
		    (list -1  0  0  0)
		    (list  0  0  0 +1)
		    (list  0  0 -1  0)))
  (define q:b
    (matrix-by-rows (list  0  0 +1  0)
		    (list  0  0  0 -1)
		    (list -1  0  0  0)
		    (list  0 +1  0  0)))
  (define q:c
    (matrix-by-rows (list  0  0  0 +1)
		    (list  0  0 +1  0)
		    (list  0 -1  0  0)
		    (list -1  0  0  0)))
  (let ((q (coordinates s))
	(qdot (velocities s)))
    (let ((Q (up->column-matrix q))
	  (QdotT (m:transpose (up->column-matrix qdot))))
      (let ((m^2 (ref (* (m:transpose Q) Q) 0 0)))
	(let ((omega^x (/ (ref (* -2 QdotT q:a Q) 0 0) m^2))
	      (omega^y (/ (ref (* -2 QdotT q:b Q) 0 0) m^2))
	      (omega^z (/ (ref (* -2 QdotT q:c Q) 0 0) m^2)))
	  (up omega^x omega^y omega^z))))))

(define qw-state->L-body (lambda (A B C) (lambda (qw-state)
  ((L-body A B C) (ref qw-state 2)))))

(define qw-state->L-space (lambda (A B C) (lambda (qw-state)
  (let ((q (coordinates qw-state)))
    (let ((Lbody ((qw-state->L-body A B C) qw-state))
          (M (quaternion->rotation-matrix (make-quaternion q))))
      (* Lbody (transpose M)))))))

(define T-quaternion-state (lambda (A B C) (lambda (s)
  (let ((q (coordinates s))
	(qdot (velocities s)))
    (let ((Q (up->column-matrix q))
	  (Qdot (up->column-matrix qdot)))
      (let ((m^2 (ref (* (m:transpose Q) Q) 0 0)))
	(let ((x (/ (* q:i Qdot) m^2))
	      (y (/ (* q:j Qdot) m^2))
	      (z (/ (* q:k Qdot) m^2))
	      (M (* Q (m:transpose Q))))
	  (* 2
	     (+ (* A (ref (* (m:transpose x) M x) 0 0))
		(* B (ref (* (m:transpose y) M y) 0 0))
		(* C (ref (* (m:transpose z) M z) 0 0)))))))))))


  
                         
                             
                             
                              
                                
                               
                                      
                                          
                                          
                                          
                                           
                        
                                             
                        
                                       
                                       
                                        
                        
                                             
                                              
                                              
                                                 
                                       
               

                                                   
                           
                                                
                                              
                                                            
                                                            
                                                            
                                            
              

                                           

                                                         
                                                    
                                    
                                         
                                              
                                                              
                 
                             
            
                                                   
                                                  
                                                
                        
                             
              
                                     
                                                       
                                      
               
  

