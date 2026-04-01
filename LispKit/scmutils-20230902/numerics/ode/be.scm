                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

;;; Backwards Euler implicit integrator. 

  
                   
                                                   
                           
                                
                                     
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
  


(define-optionals* (c-euler f qc-tolerance (convergence-tolerance scmutils:default-object))
  (let ((error-measure
	 (parse-error-measure
	  (if (default-object? convergence-tolerance) qc-tolerance convergence-tolerance))))
    (lambda (xn)
      (let ((d (f xn)))
	(define (estep dt succeed fail)
	  (let* ((predicted (vector+vector xn (scalar*vector dt d)))
		 (corrected
		  (vector+vector xn (scalar*vector dt (f predicted)))))
	    (let lp ((predicted predicted) (corrected corrected) (count 1))
	      (let ((verr (error-measure predicted corrected)))
		(if (< verr 2.0)
		    (succeed corrected count)
		    (let* ((ncorr
			    (vector+vector xn (scalar*vector dt (f corrected))))
			   (nverr (error-measure ncorr corrected)))
		      (if (< nverr verr)
			  (lp corrected ncorr (fix:+ count 1))
			  (begin (if pc-wallp? (write-line `(pc failed: ,nverr ,verr)))
				 (fail)))))))))
	estep))))
