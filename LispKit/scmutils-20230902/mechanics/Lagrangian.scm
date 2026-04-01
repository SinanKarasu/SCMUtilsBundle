                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;           Variational Mechanics
  
;;; Caution... This file is case sensitive!

;;; However, there are alternative names for the actual data types.

(define coordinate-tuple up)
(define velocity-tuple up)
(define acceleration-tuple up)
(define momentum-tuple down)

;;; Lagrangian mechanics requires a configuration
;;;   space Q, and a function L:RxQxQ' --> R

;;; Mechanical systems have state at each instant.  The state is the
;;;  information required, along with the equations of motion, to
;;;  determine the future of the system.

;;; At every instant a system has a kinematic state, which has the
;;;  time, the configuration, and the rate of change of the
;;;  configuration.  Lagrangian mechanics is formulated in terms of
;;;  the kinematic state.

;;; Kinematic states and their derivatives are represented as Scheme
;;; vectors, with components time, configuration, and derivatives.

(define (->local t q qdot . derivs)
  (apply vector t q qdot derivs))

(define ->state ->local)

(define ->L-state ->local)

(define (state->n-dof state)
  (let ((q (vector-ref state 1)))
    (if (up? q)
	(s:length q)
	1)))


;;; Selectors are provided for the components of a state.

(define (state->t state)
  (if (not (and (vector? state) (fix:> (vector-length state) 0)))
      (error "Cannot extract time from" state))
 (ref state 0))

(define (state->q state)
  (if (not (and (vector? state) (fix:> (vector-length state) 1)))
      (error "Cannot extract coordinate from" state))
  (ref state 1))

(define (state->qdot state)
  (if (not (and (vector? state) (fix:> (vector-length state) 2)))
      (error "Cannot extract velocity from" state))
  (ref state 2))

(define (state->qddot state)
  (if (not (and (vector? state) (fix:> (vector-length state) 3)))
      (error "Cannot extract acceleration from" state))
  (ref state 3))
    
(define time state->t)

(define coordinate state->q)
(define velocity state->qdot)
(define acceleration state->qddot)

(define coordinates state->q)
(define velocities state->qdot)
(define accelerations state->qddot)

(define Q     state->q)
(define Qdot  state->qdot)
(define Qdotdot  state->qddot)

(define (literal-Lagrangian-state n-dof)
  (up (literal-number (generate-uninterned-symbol 't))
      (s:generate n-dof 'up
		  (lambda (i)
		    (literal-number (generate-uninterned-symbol 'x))))
      (s:generate n-dof 'up
		  (lambda (i)
		    (literal-number (generate-uninterned-symbol 'v))))))

;;;; Chapter 1

;;; Paths in the configuration manifold are functions that give a
;;; configuration for each time.  From such a path we can construct a
;;; path in the kinematic state space.  If such a path is described 
;;; in terms of generalized coordinates, we have

  
                            
             
              
           
                  
  

(define-optionals* (path->state-path q (n scmutils:default-object))
  (if (default-object? n)
      (set! n 3)
      (assert (fix:> n 1)))
  (lambda (t)
    (list->vector
     (cons t
	   (cons (q t)
		 (let lp ((i (fix:- n 2)) (fi (D q)))
		   (if (fix:= i 0)
		       '()
		       (cons (fi t)
			     (lp (- i 1)
				 (D fi))))))))))

(define Gamma path->state-path)


  
                             

                                             
                                     
               
               
                  
                     
                                                     
                               
        
  

  
                                   
                                                                           

                       
                   
     
           
  

;;; A Lagrangian is an example of an L-function.
;;; An L-function takes  a scalar argument and 2 vector arguments
;;; (t, q, q-dot).  An L-function produces a scalar result.

(define (make-Lagrangian kinetic-energy potential-energy)
  (- kinetic-energy potential-energy))

  
                                      
                             
                             

                
                      
             
                               
                                         
                          
                          
                           

                
          
                       
                                                 
                            
                               
      
                               
                               
                                
  

;;; Given a Lagrangian, we can obtain Lagrange's equations of motion.

(define Lagrange-equations (opt*-lambda (Lagrangian (dissipation-function scmutils:default-object)) (lambda (q)
  (let ((state-path (Gamma q)))
    (if (default-object? dissipation-function)
	(- (D (compose ((partial 2) Lagrangian) state-path))
	   (compose ((partial 1) Lagrangian) state-path))
	(- (D (compose ((partial 2) Lagrangian) state-path))
	   (compose ((partial 1) Lagrangian) state-path)
	   (- (compose ((partial 2) dissipation-function) state-path))))))))


  
                                           
                               
                                                        
                                                       
  


  
                     
                                    
                      
                        

                 
                                            
             
      
            

                
                                            
                         
      
                        

                                                      
                                     

                                
                               
                             
                           
                              

                
                                          
                         
      
                                        

                
                                          
                                                   
      
                                    
                                                       
  

  
                                            
                              
                             
                        
                                           

                
                      
                                   
                                          
                              
      
                              
                                           


                                           
                              
                             
                           
                               

                
                       
                                                     
                                                                  
      
     
                            
                                                                 
                                                 
                            
                                                                 
                                                  
  

  
                                                                      
                                                                
                           


                                     
                              
                                
                       
                         
                             
                                
                 
                           
                                      
                  

                
                      
                                               
                                          
                                
      
     
                                       
                            
                  
                                       
                                               
  

  
                                 

                                        
                              
                         
                          
                       

                
                      
                                                          
                                         
                                          
                              
      
                                                              
                                                               
  

  
                                                                    
                                                                  
                      

                                          
                              
                         
                        
                       
                     
                           
                 
                                                             
                                                       
                                        
                                       
                                   
                                 

                
                                                        
                                          
                                  
      
     
                                                       
                                                    
                              
                               
                                             
                               
                                                  


                   

                                  
                               
                       
                     
                  
                              
                                

                                
                                     
                              
                                  
                                   
                                
                          
                     
                  

                                  
                           
                               


                
                      
                                     
                            
                                  
      
     
                                                       
                                                    
                              
                               
                                             
                               
                                                  
   

  
                                                         

                                  
                                  
                             
                                        
                               

                                        
                                
                     

                
                                            
                                   
                             
      
                        
                            
                                           
  

  
                                                  

                                      
                              
                     
                                                               
                                       
                                        
                                  
                            
               

                
                                                  
                    
                                                                      
                                                                        
      
     
      
                                 
                                                                   
                                 
                                                                    
      
                                 
                                                                   
                                 
                                                                     
  

;;; For integrating Lagrange's equations we need them in a form which 
;;; has the highest derivative isolated.
;;; The following is an explicit solution for the second-derivative 
;;; from Lagrange's equations, based on the operator form above:

  
                                             
                                    
                                     
                                 
                                    
                                 
                      
                                       
              

                                    
                           
                            
           
                             
                                           
                         

                                            
                           
                            
                                  
                           
                     
            
                       
                                     
          
  

  
                                                     

                                                                            
                                            
                               
                         
                               
                               
                         
         
                           
                                  
             
                               
                        
                                               
                               
                               
                         
                  
                           
                                  
               

                                                                            
                                            
                               
                         
            
                                   
                            
                        
          
           
                      
                                    
                
                               
                        
                                               
            
                                   
                            
                        

          
                    
                      
                                    
                  
  

(define Lagrangian->acceleration (opt*-lambda (L (dissipation-function scmutils:default-object)) (lambda (state)
  (let ((P ((partial 2) L))
	(F ((partial 1) L)))
    (if (default-object? dissipation-function)
	(solve-linear-left (((partial 2) P) state)
                           ((- F
                               (+ ((partial 0) P) 
                                  (* ((partial 1) P) velocity)))
                            state))
	(solve-linear-left (((partial 2) P) state)
                           ((- (- F
                                  ((partial 2) dissipation-function))
                               (+ ((partial 0) P) 
                                  (* ((partial 1) P) velocity)))
                            state)))))))

  
                                                                   
                                                                    

                
                                                             
             
                                
                                       
   
   
                                            
                                          
                                      
                                           
   
                                                         
                                          
                             
                                                  
                             
                                                    
  

;;; Lagrange equations in first-order form.

(define Lagrange-equations-1 (lambda (L) (lambda (q v)
  (let ((local-path (qv->local-path q v)))
    (- (D local-path)
       (compose (local-state-derivative L)
		local-path))))))

(define local-state-derivative (lambda (L) (lambda (local)
  (->local 1
	   (velocity local)
	   ((Lagrangian->acceleration L) local)))))

(define Lagrange-equations-first-order
        Lagrange-equations-1)

(define qv->local-path (lambda (q v) (lambda (t)
  (->local t (q t) (v t)))))

  
                                      
                                          
                     
                 
                                             
                                                     
                                        
  

  
                
                                            
                                          
                                           
                                          
                                            
      
     
                                                                  
                                                                             
  

  
                                        
                                                    
                   
         
        
                       
                               
  

(define-optionals* (Lagrangian->state-derivative L (dissipation-function scmutils:default-object))
  (if (default-object? dissipation-function)
      (let ((acceleration (Lagrangian->acceleration L)))
	(lambda (state)
	  (up
	   1
	   (velocity state)
	   (acceleration state))))
      (let ((acceleration (Lagrangian->acceleration L dissipation-function)))
	(lambda (state)
	  (up
	   1
	   (velocity state)
	   (acceleration state))))))

  
                 
                                                     
                                    
                            
     
            
                                 
                                               
  

;;; Given a Lagrangian, we can make an energy function on (t, Q, Qdot). 

(define (Lagrangian->energy L)
  (let ((P ((partial 2) L)))
    (- (* P velocity) L)))


;;; On a trajectory there may be power lost (if dissipation)
;;;  The following produces the power lost.  

(define Lagrangian->power-loss (lambda (L) (lambda (q)
  (D (compose (Lagrangian->energy L)
	      (Gamma q))))))

  
                 

                                      
                                         
                             
                   
  

  
                                                                      
                              

                
          
                                                                  
          
                                                                      
      
                                                
                               
             


                                                    

                
                                                                      
                                                                    
      
                                                        
                                             
                                     
                               

                                                                  
                                         
  

  
                                                            

                                
                        
                              
                                
                       
                           
                         
                             
                                 
                                
              
                        
                                  
                                                 

                         
                    
                                         
              
                          


                
                                                     
             
                                            
                                                      
     
                                                
                             
                     
                                                         
   

                
                                                     
              
                                            
                                                      
                
                               
                                                   
  
