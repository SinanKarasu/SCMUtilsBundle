                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; THE PENDULUM

;; [scmutils-lispkit] stripped MIT declare form

;;; definition H = p^2/(2alpha) - beta cos(theta)
;;; ASSUME alpha > 0 and beta > 0
;;; alpha = ml^2  beta = mgl for ordinary pendulum

(define Hpendulum (lambda (alpha beta) (lambda (state)
  (let ((theta (state->q state))
	(ptheta (state->p state)))
    (- (/ (square ptheta) (* 2 alpha))
       (* beta (cos theta)))))))

(define (pendulum-sysder alpha beta)
  (Hamiltonian->state-derivative (Hpendulum alpha beta)))

(define pendulum-Hamiltonian Hpendulum)

;;;----------------------------------------------------------------
;;; oscillating case

(define (pendulum-oscillating-frequency alpha beta E)
  (let ((k (sqrt (/ (+ E beta) (* 2. beta))))
	(omega0 (sqrt (abs (/ beta alpha)))))
    (/ (* pi omega0) (* 2. (first-elliptic-integral k)))))

(define (pendulum-oscillating-angle alpha beta E)
  (let ((k (sqrt (/ (+ E beta) (* 2. beta))))
	(omega-0 (sqrt (/ beta alpha))))
    (lambda (time)
      (Jacobi-elliptic-functions 
       (* omega-0 time) 
       k
       (lambda (sn cn dn)
	 (* 2. (asin (* k sn))))))))

(define (pendulum-oscillating-angular-momentum alpha beta E)
  (let ((k (sqrt (/ (+ E beta) (* 2. beta))))
	(omega-0 (sqrt (/ beta alpha))))
    (lambda (time)
      (Jacobi-elliptic-functions 
       (* omega-0 time) 
       k
       (lambda (sn cn dn)
	 (* 2. alpha omega-0 k cn))))))

  

                                                          
                     

                                    

  

(define (pendulum-oscillating-action alpha beta E)
  (let ((k^2 (/ (+ beta E) (* 2. beta))))
    (if (= k^2 1.)
	(* (/ 8. pi) (sqrt (* beta alpha)))
	(elliptic-integrals 
	 (sqrt k^2)
	 (lambda (Kk Ek)
	   (* (/ 8. pi) 
	      (sqrt (* beta alpha))
	      (- Ek (* (- 1. k^2) Kk))))))))

(define pendulum-oscillating-action-to-E (lambda (alpha beta) (lambda (action)
  (let ((f (/ action (* (/ 8. pi) (sqrt (* beta alpha))))))
    (let ((k (pendulum-inverse-f f)))
      (* beta (- (* 2. (square k)) 1.)))))))

;;; action angle -pi to pi
(define (pendulum-oscillating-phase alpha beta)
  (let ((omega-0 (sqrt (/ beta alpha))))
    (lambda (state)
      (let ((theta (state->q state))
	    (ptheta (state->p state)))
	(let ((E ((Hpendulum alpha beta) state)))
	  (if (> E (- beta))
	      (let ((k (sqrt (/ (+ E beta) (* 2. beta))))
		    (period (/ |2pi| (pendulum-frequency alpha beta E))))
		(let* ((sin-phi (/ (sin (/ theta 2.)) k))
		       (dt0 (/ (elliptic-integral-F (asin sin-phi) k) omega-0)))
		  (let ((dt (if (< ptheta 0) (- (/ period 2.) dt0) dt0)))
		    ((principal-value pi) (* |2pi| (/ dt period))))))
	      (error "at the fixed point the phase is undefined")))))))

;;; time from theta=0 to state
(define pendulum-oscillating-dt (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state))
	(phase ((pendulum-oscillating-phase alpha beta) state)))
    (let ((period (/ |2pi| (pendulum-frequency alpha beta E))))
      (* phase (/ period |2pi|)))))))

(define pendulum-oscillating-aa-state-to-state (lambda (alpha beta) (lambda (aa-state)
  (let ((angle (state->q aa-state))
	(action (state->p aa-state)))
    (let* ((E ((pendulum-oscillating-action-to-E alpha beta) action))
	   (period (/ |2pi| (pendulum-frequency alpha beta E))))
      (let ((dt (* (/ period |2pi|) angle)))
	(->H-state (state->t aa-state)
		   ((pendulum-oscillating-angle alpha beta E) dt)
		   ((pendulum-oscillating-angular-momentum alpha beta E) dt))))))))
	      
  

                                                              
                                                                            
           
       
                                                      

                                          

  

  
                               
                                                                   
                                           
                                                                     
                                                           
                                                  
  

(define pendulum-oscillating-state-to-aa-state (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state)))
    (let ((action (pendulum-oscillating-action alpha beta E))
	  (angle ((pendulum-oscillating-phase alpha beta) state)))
      (->H-state (state->t state) angle action))))))

;;;----------------------------------------------------------------
;;; ciculating case

(define (pendulum-circulating-frequency alpha beta E)
  (let ((k (sqrt (/ (* 2. beta) (+ E beta))))
	    (omegaR (sqrt (abs (/ (+ E beta) (* 2. alpha))))))
	(/ (* pi omegaR) (first-elliptic-integral k))))

(define (pendulum-circulating-angle alpha beta E)
  (let ((k (sqrt (/ (* 2. beta) (+ E beta))))
	(omega-R (sqrt (abs (/ (+ E beta) (* 2. alpha)))))
	(period (/ |2pi| (pendulum-frequency alpha beta E))))
    (lambda (time)
      (Jacobi-elliptic-functions 
       (* omega-R ((principal-range period) time))
       k
       (lambda (sn cn dn)
	 (* 2. (asin sn)))))))

(define (pendulum-circulating-angular-momentum alpha beta E)
  (let ((k (sqrt (/ (* 2. beta) (+ E beta))))
	(omega-R (sqrt (abs (/ (+ E beta) (* 2. alpha)))))
	(period (/ |2pi| (pendulum-frequency alpha beta E))))
    (lambda (time)
      (Jacobi-elliptic-functions 
       (* omega-R ((principal-range period) time))
       k
       (lambda (sn cn dn)
	 (* 2. alpha omega-R dn))))))

  
                                 

                                       
                                                        
                           
  
                
  

  

                                                        
                                   
                                                  
                                                
                                                       

  

(define (pendulum-circulating-action alpha beta E)
  (let* ((k (sqrt (/ (* 2. beta) (+ beta E))))
	 (Ek (second-elliptic-integral k)))
    (* (/ 4. pi) 
       (sqrt (* beta alpha))
       (/ Ek k))))

(define pendulum-circulating-action-to-E (lambda (alpha beta) (lambda (action)
  (let ((g (/ action (* (/ 4. pi) (sqrt (* beta alpha))))))
    (let ((k (pendulum-inverse-g g)))
      (let ((k^2 (square k)))
	(/ (* beta (- 2. k^2)) k^2)))))))  


(define pendulum-circulating-phase (lambda (alpha beta) (lambda (state)
  (let ((theta (state->q state))
	(ptheta (state->p state)))
    (let ((E ((Hpendulum alpha beta) state)))
      (let ((k (sqrt (/ (* 2. beta) (+ E beta))))
	    (omega-R (sqrt (abs (/ (+ E beta) (* 2. alpha)))))
	    (period (/ |2pi| (pendulum-frequency alpha beta E))))
	(let ((dt (/ (elliptic-integral-F 
		      (/ ((principal-value pi) theta) 2.) k)
		     omega-R)))
	  ((principal-value pi) (* |2pi| (/ dt period))))))))))
	  
;;; time from theta=0 to state
(define pendulum-circulating-dt (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state))
	(phase ((pendulum-circulating-phase alpha beta) state)))
    (let ((period (/ |2pi| (pendulum-frequency alpha beta E))))
      (* phase (/ period |2pi|)))))))

(define pendulum-circulating-aa-state-to-state (lambda (alpha beta) (lambda (aa-state)
  (let ((angle (state->q aa-state))
	(action (state->p aa-state)))
    (let* ((E ((pendulum-circulating-action-to-E alpha beta) action))
	   (period (/ |2pi| (pendulum-frequency alpha beta E))))
      (let ((dt (* (/ period |2pi|) angle)))
	(->H-state (state->t aa-state)
		   ((pendulum-circulating-angle alpha beta E) dt)
		   ((pendulum-circulating-angular-momentum alpha beta E) dt))))))))


  
                                                              
                                                                            
       
                                            
                                                      
  

  
                               
                                                                   
                                           
                                                                     
                                                           
                                                  
  

(define pendulum-circulating-state-to-aa-state (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state)))
    (let ((action (pendulum-circulating-action alpha beta E))
	  (angle ((pendulum-circulating-phase alpha beta) state)))
      (->H-state (state->t state) angle action))))))

(define (pendulum-f k)
  (if (= k 1.)
      1.
      (elliptic-integrals 
       k 
       (lambda (Kk Ek)
	 (- Ek (* (- 1. (square k)) Kk))))))

(define (pendulum-g k)
  (/ (second-elliptic-integral k) k))

(define (pendulum-inverse-f fk) 
  (let ((sfk (sqrt fk)))
    (bisect (lambda (k) 
	      (- (sqrt (pendulum-f k)) sfk))
	    0. 1. 1.e-10)))

(define (pendulum-inverse-g gk)
  (let ((inv-gk (/ 1. gk)))
    (bisect (lambda (k) 
	      (if (= k 0.)
		  (- inv-gk)
		  (- (/ 1. (pendulum-g k)) inv-gk)))
	    0.0 1. 1.e-10)))


;;;----------------------------------------------------------------
;;; separatrix case

(define pendulum-separatrix-angle (lambda (alpha beta) (lambda (time)
  (let ((omega-0 (sqrt (abs (/ beta alpha)))))
    (* 2. (gudermannian (* omega-0 time)))))))

(define pendulum-separatrix-angular-momentum (lambda (alpha beta) (lambda (time)
  (let ((theta ((pendulum-separatrix-angle alpha beta) time)))
    (sqrt (* 2. alpha beta (+ 1. (cos theta))))))))

(define (gudermannian x)
  (- (* 2. (atan (exp x))) pi/2))

(define (inverse-gudermannian x)
  (log (tan (+ (/ x 2.) pi/4))))


;;; area of "eye"
(define (pendulum-separatrix-action alpha beta)
  (* (/ 8. pi) (sqrt (* alpha beta))))

;;;----------------------------------------------------------------
;;; pendulum state advancer

(define pendulum-advance (lambda (alpha beta) (lambda (state) (lambda (time)
  (let ((E ((Hpendulum alpha beta) state)))
    (if (< E beta)
	(let ((dt ((pendulum-oscillating-dt alpha beta) state)))
	  (let ((t (+ dt (- time (state->t state)))))
	    (->H-state time
		       ((pendulum-oscillating-angle alpha beta E) t)
		       ((pendulum-oscillating-angular-momentum alpha beta E) t))))

	(if (> (state->p state) 0)
	    (let ((dt ((pendulum-circulating-dt alpha beta) state)))
	      (let ((t (+ dt (- time (state->t state)))))
		(->H-state time
			   ((pendulum-circulating-angle alpha beta E) t)
			   ((pendulum-circulating-angular-momentum alpha beta E) t))))
	    (let ((dt ((pendulum-circulating-dt alpha beta) 
		       (->H-state (- (state->t state))
				  (- (state->q state))
				  (- (state->p state))))))
	      (let ((t (+ dt (- time (state->t state)))))
		(->H-state 
		 time
		 (- ((pendulum-circulating-angle alpha beta E) t))
		 (- ((pendulum-circulating-angular-momentum alpha beta E) t)
		    )))))))))))
	

(define pendulum-integration (lambda (alpha beta eps) (lambda (state) (lambda (time)
  (let ((state2
	 ((state-advancer pendulum-sysder alpha beta)
	  state (- time (state->t state)) eps)))
    (->H-state (state->t state2)
	     ((principal-value pi) (state->q state2))
	     (state->p state2)))))))
  


;;;----------------------------------------------------------------
;;; series solutions

  
                                                                            
                                             
                                 
                                                                  
                      
                                           
                            
                                                      
                                           

                                                                            
                                             
                                                    
                                                                  
                             
                             
                            
                                                      
                       
                                               

                                      
                             
                                       
                       
                                                   
      
                                     
                                    
                                          
                                       

  


  

                                                            
                                           
                                                   
                         
                    
                                             
                                        
                                                                  
                       
                                          
                             
                                                       
                                                                  
                                             
                                                    
                                                                  
                              
                              
                             
                                                       
                        
                                                                          

             
                                    
                                            
    
                                                     
                                                    
                                                     
                                                      
                                                      
                                                        
                                                      
                                                       
                                                       
                                                        
           

  

    
  
  
                                                               

                        
                          
               
                
                                                            
         
        
                     

                        
                          
               
                
                                                            
         
        
                     

                        
                          
               
                
                                                            
         
        
                     

                        
                          
               
                
                                                            
         
        
                     

                                                                   

                                                          
                                                            
                                      
                       
                                                  
                                                     
                          

                                                          
                                                            
                                      
                       
                                            
                                               
                         

                                                          
                                                            
                                     
                       
                                            
                                               
                         

                                                          
                                                            
                                     
                       
                                                  
                                                     
                         

  

;;;----------------------------------------------------------------

(define (pendulum-frequency alpha beta E)
  (cond ((< E beta) (pendulum-oscillating-frequency alpha beta E))
	((> E beta) (pendulum-circulating-frequency alpha beta E))
	(else
	 0.)))

;;;----------------------------------------------------------------
;;; global action angle coordinates for pendulum

  

                   
              
              

                         
                                                      
                                                 

                         
   

  

(define pendulum-state-to-global-aa-state (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state)))
    (cond ((< E beta)
	   ((pendulum-oscillating-state-to-aa-state alpha beta) state))
	  ((and (> E beta) (> (state->p state) 0.))
	   (let ((aa-state 
		  ((pendulum-circulating-state-to-aa-state alpha beta)
		   state)))
	     (->H-state (state->t state)
			(* 0.5 (state->q aa-state))
			(* 2.0 (state->p aa-state)))))
	  ((and (> E beta) (< (state->p state) 0.))
	   (let ((aa-state 
		  ((pendulum-circulating-state-to-aa-state alpha beta)
		   state)))
	     (->H-state (state->t state)
			((principal-value pi)
			 (- pi (* 0.5 (state->q aa-state))))
			(* 2.0 (state->p aa-state)))))
	  ((= E beta)
	   'go-figure))))))

(define (pendulum-global-aa-state-to-state alpha beta)
  (let ((separatrix-action (pendulum-separatrix-action alpha beta)))
    (lambda (aa-state)
      (let ((angle (state->q aa-state))
	    (action (state->p aa-state)))
	(cond ((< action separatrix-action)
	       ((pendulum-oscillating-aa-state-to-state alpha beta) aa-state))
	      ((> action separatrix-action)
	       (if (and (< angle pi/2) (>= angle -pi/2))
		   ((pendulum-circulating-aa-state-to-state alpha beta)
		    (->H-state (state->t aa-state)
			       (* 2. (state->q aa-state))
			       (* 0.5 (state->p aa-state))))
		   (let ((state
			  ((pendulum-circulating-aa-state-to-state alpha beta)
			   (->H-state (state->t aa-state)
				      (* 2. (state->q aa-state))
				      (* 0.5 (state->p aa-state))))))
		     (->H-state (state->t state)
				(- (state->q state))
				(- (state->p state))))))
	      ((= action separatrix-action)
	       'oh-well))))))


