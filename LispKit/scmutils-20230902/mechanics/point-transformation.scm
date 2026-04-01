                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Makes a canonical point transformation from a 
;;;  time-invariant coordinate transformation T(q)

(define F->CH (lambda (F) (lambda (H-state)
  (up (time H-state)
      (F H-state)
      (solve-linear-right (momentum H-state)
                          (((partial 1) F) H-state))))))

(define F->CT F->CH)

(define F->K (lambda (F) (lambda (H-state)
  (- (* (solve-linear-right (momentum H-state)
                            (((partial 1) F) H-state))
        (((partial 0) F) H-state))))))

  
                                                   

                           
                           
                        
                                  
                                                     

                          
                             
                                       
                             

  
  

                               
                              
                      
                             
                               

                
                                               
                        
               
                                       
                                            
        
                             
                                               

  

