                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; (declare (usual-integrations))

;;; periodically driven pendulum

  

                                               
                                                   
  

(define Ldp (lambda (ml^2 mlg mlAw^2 omega) (lambda (state)
  (let ((t (state->t state))
	(theta (state->q state))
	(thetadot (state->qdot state)))
    (+ (* 1/2 ml^2 (square thetadot))
       (* (cos theta) (- mlg (* mlAw^2 (cos (* omega t))))))))))

  
                                   
                                                         

  

(define Hdp (lambda (ml^2 mlg mlAw^2 omega) (lambda (state)
  (let ((t (state->t state))
	(theta (state->q state))
	(ptheta (state->p state)))
    (- (* 1/2 (/ (square ptheta) ml^2))
       (* (cos theta) (- mlg (* mlAw^2 (cos (* omega t))))))))))

(define (dp-sysder ml^2 mlg mlAw^2 omega)
  (Hamiltonian->state-derivative (Hdp ml^2 mlg mlAw^2 omega)))

(define (dp-map ml^2 mlg mlAw^2 omega)
  (let ((n 5) (pv (principal-value pi)))
    (let ((dt (/ |2pi| (* n omega))))
      (lambda (theta ptheta cont fail)
	(let loop ((state (->H-state 0. theta ptheta)) (n n))
	  (if (fix:= n 0)
	      (let ((theta (pv (state->q state)))
		    (ptheta (state->p state)))
		(cont theta ptheta))
	      (loop ((state-advancer 
		      dp-sysder
		      ml^2 mlg mlAw^2 omega)
		     state 
		     dt
		     1.e-13) 
		    (fix:- n 1))))))))
  
                                   
                            
                          
                  
                                  
                      
                           
                             
                           
                                        
                                  
                                   
                      
                           
                      
                         
            
                          
              
          
                        

                                    
                            
                          
                  
                                  
                      
                           
                             
                           
                                        
                                  
                                   
                      
                           
                      
                        
                     
                         
              
          
                        

  
                                  
                                
                                            
                    
  
  

  
                                  
                    
                    

                      
                      
                            
                                         
                            
                    
                                    
                  
                                     
               

                                  
              
                                  
                
                    

                                               
                

                                                                           
     
                  
                            
                                 
  

(define (dp-aa-map ml^2 mlg mlAw^2 omega)
  (let ((n 5) (pv (principal-value pi)))
    (let ((dt (/ |2pi| (* n omega))))
      (lambda (phi J cont fail)
	(let ((state ((pendulum-global-aa-state-to-state ml^2 mlg)
		      (->H-state 0. phi J))))
	  (let loop ((state state) (n n))
	    (if (fix:= n 0)
		(let ((theta (pv (state->q state)))
		      (ptheta (state->p state)))
		  (let ((state ((pendulum-state-to-global-aa-state ml^2 mlg)
				(->H-state 0. theta ptheta))))
		    (cont (pv (state->q state)) (state->p state))))
		(loop (ode-advancer (dp-sysder-compiled ml^2 mlg mlAw^2 omega) 
				    state 
				    dt
				    1.e-13) 
		      (fix:- n 1)))))))))

  

                                  
                      
                      
                            
                                         
                            
                    
                                    
                  
                                        
               
                 
                     
                     
  


