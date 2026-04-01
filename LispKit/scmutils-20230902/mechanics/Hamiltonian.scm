                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Hamiltonian mechanics requires a phase
;;;   space QxP, and a function H:RxQxP --> R

;;; A system has a dynamic state, which has the time, the
;;; configuration, and the momenta.  Hamiltonian mechanics is
;;; formulated in terms of the dynamic state.

(define (->H-state t q p)
  (vector t q p))

(define (H-state? s)
  (and (up? s)
       (fix:= (s:length s) 3)
       (numerical-quantity? (ref s 0))
       (or (and (numerical-quantity? (ref s 1))
                (numerical-quantity? (ref s 2)))
           (and (up? (ref s 1))
                (down? (ref s 2))
                (= (s:dimension (ref s 1))
                   (s:dimension (ref s 2)))))))

(define (compatible-H-state? s)
  (and (down? s)
       (fix:= (s:length s) 3)
       (numerical-quantity? (ref s 0))
       (or (and (numerical-quantity? (ref s 1))
                (numerical-quantity? (ref s 2)))
           (and (down? (ref s 1))
                (up? (ref s 2))
                (= (s:dimension (ref s 1))
                   (s:dimension (ref s 2)))))))


(define (state->p state)
  (if (not (and (vector? state) (fix:> (vector-length state) 2)))
      (error "Cannot extract momentum from" state))
  (ref state 2))

(define momentum state->p)
(define momenta state->p)
(define P     state->p)


(define (state->qp dynamic-state)
  (vector-tail dynamic-state 1))

(define (literal-Hamiltonian-state n-dof)
  (up (literal-number (generate-uninterned-symbol 't))
      (s:generate n-dof 'up
		  (lambda (i)
		    (literal-number (generate-uninterned-symbol 'x))))
      (s:generate n-dof 'down
		  (lambda (i)
		    (literal-number (generate-uninterned-symbol 'p))))))


(define Lstate->Hstate (lambda (L) (lambda (Ls)
  (up (time Ls)
      (coordinate Ls)
      (((partial 2) L) Ls)))))

(define Hstate->Lstate (lambda (H) (lambda (Hs)
  (up (time Hs)
      (coordinate Hs)
      (((partial 2) H) Hs)))))

(define (H-state->matrix s)
  (s->m (compatible-shape s) s 1))

;; (define (matrix->H-state m)
;;   (assert (= (m:num-cols m) 1))
;;   (assert (and (odd? (m:num-rows m))
;; 	       (> (m:num-rows m) 2)))
;;   (let ((n (quotient (- (m:num-rows m) 1) 2)))
;;     (let ((s (up (generate-uninterned-symbol)
;; 		 (s:generate n 'up generate-uninterned-symbol)
;; 		 (s:generate n 'down generate-uninterned-symbol))))
;;       (m->s (compatible-shape s) m 1))))

(define (matrix->H-state m s)
  (assert (= (m:num-cols m) 1))
  (assert (and (odd? (m:num-rows m))
	       (> (m:num-rows m) 2)))
  (m->s (compatible-shape s) m 1))

(define (degrees-of-freedom H-state)
  (assert (= (s:length H-state) 3))
  (assert (= (s:dimension (coordinate H-state))
             (s:dimension (momentum H-state))))
  (s:dimension (coordinate H-state)))

  
                                                                       
  
                              
  

                
                 
                           
             
             
               
                  
  
                                                                 
  
  

(define (make-Hamiltonian kinetic-energy potential-energy)
  (+ kinetic-energy potential-energy))

(define Hamilton-equations (lambda (Hamiltonian) (lambda (q p)
  (let ((H-state-path (qp->H-state-path q p))
	(dH (Hamiltonian->state-derivative Hamiltonian)))
    (- (D H-state-path)
       (compose dH
                H-state-path))))))

(define qp->H-state-path (lambda (q p) (lambda (t)
  (->H-state t (q t) (p t)))))

(define Hamiltonian->state-derivative (lambda (Hamiltonian) (lambda (H-state)
  (->H-state 1
             (((partial 2) Hamiltonian) H-state)
             (- (((partial 1) Hamiltonian) H-state))))))

;;; For compatibility with 1st edition
(define phase-space-derivative
  Hamiltonian->state-derivative)


(define D-phase-space (lambda (H) (lambda (s)
  (up 0 (((partial 2) H) s) (- (((partial 1) H) s))))))

;;; If we express the energy in terms of t,Q,P we have the Hamiltonian.
;;; A Hamiltonian is an example of an H-function: an H-function takes
;;; 2 vector arguments and a scalar argument (t, Q, P).  It produces a
;;; scalar result.   

  
                                     
                                
                               
                             
                                 

                 
                      
                     
            
                                                         
                                            
                                             
                                            
                                              
        
   
  
                                       
                                        
                                                    
                                                      
  

;;; If we express the energy in terms of t,Q,P we have the Hamiltonian
;;;        H(t,Q,P) = P*Qdot - L(t, Q, Qdot(t, Q, P))
;;; To do this we need to invert P(t, Q, Qdot) to get Qdot(t, Q, P).
;;; This is easy when L is a quadratic form in Qdot:
;;;        L(t, Q, Qdot) = 1/2*Qdot*M*Qdot + B*Qdot - V
;;; Fortunately this is the case in almost all of Newtonian mechanics,
;;; otherwise the P(t,Q,Qdot) function would be much more difficult to
;;; invert to obtain Qdot(t,Q,P).

;;; Assume that F is quadratic in its arguments
;;;  F(u) = 1/2 A u u + b u + c
;;;  then v = A u + b, so u = A^(-1) (v - b)

  
                                        
                       
                 
                              
                                
                             
                                  
                                 
       

                     
                    
                                             
                       
             


                                                            
                                                   

                                        
                       
                 
                                    
                                
                             
                                       
                                                  
                                 
       
  

;;; This ugly version tests for correctness of the result.

(define (Legendre-transform-procedure F)
  (let ((untested? #t)
	(w-of-v (D F)))
    (define (putative-G w)
      (let ((z (compatible-zero w)))
        (let ((M ((D w-of-v) z))
              (b (w-of-v z)))
	  (if (and untested? (zero? (simplify (determinant M))))
	      (error "Legendre Transform Failure: determinant=0"
		     F w))
          (let ((v (solve-linear-left M (- w b))))
	    (- (* w v) (F v))))))
    (define (G w)
      (if untested?
	  (let ((thing (typical-object w)))
	    (if (not (simple:equal?
		      (simplify
		       ((compose w-of-v (D putative-G))
			thing))
		      (simplify thing)))
		(error "Legendre Transform Failure: not quadratic"
		       F w)
		(set! untested? #f))
	    'tested))
      (putative-G w))
    G))

(define Legendre-transform
  (make-operator Legendre-transform-procedure
                 'Legendre-transform))

;;; Notice that Lagrangians and Hamiltonians are symmetrical with
;;; respect to the Legendre transform.

(define Lagrangian->Hamiltonian-procedure (lambda (the-Lagrangian) (lambda (H-state)
  (let ((t (time H-state))
	(q (coordinate H-state))
	(p (momentum H-state)))
    (define (L qdot)
      (the-Lagrangian (->L-state t q qdot)))
    ((Legendre-transform-procedure L) p)))))

(define Lagrangian->Hamiltonian
  (make-operator Lagrangian->Hamiltonian-procedure
                 'Lagrangian->Hamiltonian))


(define Hamiltonian->Lagrangian-procedure (lambda (the-Hamiltonian) (lambda (L-state)
  (let ((t (time L-state))
	(q (coordinate L-state))
	(qdot (velocity L-state)))
    (define (H p)
      (the-Hamiltonian (->H-state t q p)))
    ((Legendre-transform-procedure H) qdot)))))

(define Hamiltonian->Lagrangian
  (make-operator Hamiltonian->Lagrangian-procedure
                 'Hamiltonian->Lagrangian))


  
                                   
                              
                                
                              
                                 

                 
                          
                    
                        
                                  
               
                                     
                                          
          
                             
                              
  

  
                                     
                              
                                
                       
                         
                             
                                
                 
                           
                                      
                  

                
                           
                                               
               
                                       
                                            
        
                             
                                               

                
                      
                              
                                                   
                                          
                                             
                                          
                                              
      
   
  
                                       
                                                               
      
                
                  
                                                        
                 

                                                                       
                                                     

                
                      
                            
                        
                   
                           
                                          
                               
                                          
                                
      
     
                                          
                                                           
         
                   
                            
                                                    
                    

                                     
                              
                             
                               
                                 
                                
                                   
                          
                            
             
                  
  

  
                                
                               
                             
                           
                              

                
                      
                                                 
                                            
                               
                                          
                              
      
     
                                              
                                        
                                                       
                                                  

                                                    
                               

                                        
                              
                         
                          
                       

                
                          
                                          
                      
                             
                         
               
                                   
                                    
                
                           
                           
                               
                                

                
                      
                            
                                            
                        
                        
                            
                                            
                               
                                          
                              
      
   
  
                                           
                                            
                                                    
                                                      

  

  
                                                         

                                      
                              
                     
                                                               
                                       
                                        
                                  
                            
               

                
                      
                            
                                 
                                                              
                                   
                                                
                                    
                                                            
                                 
                                              
                                   
      
     
                                                   
                                             
                                            
                                              
               
                   
                         
                                                   
                   
                         
                                                    
        
                   
                         
                                                   
                   
                         
                                                      
  

  
                                     


                                            
                              
                                
                           
                                 
                               
                                
                 
                                
                                                
                 
                                                       
                                   


                
                                                            
               
                                      
                                               
                      
                               
                                                                             
                                 
                                                                
                                                         
  

  
                                          

                
                      
                            
                                      
                                              
                              
                               
                                              
                              
                                
      
   
  
    
                                            
                
                                                                     
                                                         
    
              
                         
                                                                               
                                                                     
      
    
                                                                   
                  
                                                                  
                                                      
                                     
                                                                               
                                                                               
                                          
                                                              
               
                 
  

;;; The Poisson Bracket is a differential operator on H-functions:
  
                                                                
                             
                                        
                                          

                             
                                            
                       
                           
                                  
           
      
                                                   
   
                
                                     
                  
                                         
                
                                     
                  
                                         
      
                                        
                                            
  

(define Poisson-bracket (lambda (f g) (lambda (x)
  (let ((fx (f x)) (gx (g x)))
    (cond ((or (structure? fx) (structure? gx))
	   (s:map/r (lambda (af)
		      (s:map/r (lambda (ag)
				 ((Poisson-bracket
				   (compose (apply component af) f)
				   (compose (apply component ag) g))
				  x))
			       (structure->access-chains gx)))
		    (structure->access-chains fx)))
	  (else
	   ((- (* ((partial 1) f) ((partial 2) g))
	       (* ((partial 2) f) ((partial 1) g)))
	    x)))))))

  
                     
                                            
                                     
                                      
                                            
                                     
                                       
              
                                           
  

  
          
                      
                  
                     
                        
          

          
                      
                  
                     
                        
          

              
                                    
        
                                        
        
                                                      
                                                       
        
                                                      
                                                       
                                                      
                                                       
                                                      
                                                        
  

  
                                                
                                                
                                                

                   
                                                 
                                          
                                           
                                        
 
  

  
                                              
                                              
                                              

                                             
                                             
                                             

                                 
                                               

                                     
                                     
                                     
                          

                
                
                                 
                                       

                                     
                                                              

                                                                     
                                                                     
                              

                            
                        
                        
                       
                
                 
                                                                   
                                              
        

                                            

                                                         
                                              
                                   
              
 
  

  
                                   
                                                        

   
                      

                   
              
                
                      
  

                    
                                   

                
                
                                 
                                       

                                             
 
                                
 

                    
                                   
                                   

                    
                                                           
                                   

                        
                                             

    
                                        
                                    
             
                           
                                     
               
 

    
                                                     
             
                                       
               
          

                                     
              
                                       

                                       
              
                                  
  

(define (commutator op1 op2)
  (- (* op1 op2) (* op2 op1)))

(define (anticommutator op1 op2)
  (+ (* op1 op2) (* op2 op1)))


;;; We define the Lie derivative of F, as a derivative-like operator,
;;;  relative to the given Hamiltonian-like function, H.
;;; Generalization and redefinition in calculus/Lie.scm

(define (Lie-derivative H)
  (make-operator
   (lambda (F)
     (Poisson-bracket F H))
   `(Lie-derivative ,H)))

;;; the flow derivative generalizes the Lie derivative to 
;;; allow for time dependent H and F ---
;;; computes the "time" derivative of F along the flow specified by H

(define (flow-derivative H)
  (make-operator 
   (lambda (F)
     (+ ((partial 0) F)
	(Poisson-bracket F H)))
   `(flow-derivative ,H)))

  
                       

                                                
                                                
                                                

                               
                               

                             
                                         
        
                                        
 
  
