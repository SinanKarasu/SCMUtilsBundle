                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;   Rotation Matrix to Euler Angles -- GJS, 28 Sept 2020

;;; Our Euler Angle convention:
;;;   M(theta, phi, psi) = R_z(phi)*R_x(theta)*R_z(psi)

  
                                
  
               
                                                                         
                                                                            
                                 
                                                                      
                                                                         
                                    
                                                                        
  
  

(define-optionals* (M->Euler M (tolerance-in-ulps scmutils:default-object))
  (let* ((tolerance
          (if (default-object? tolerance-in-ulps)
              *machine-epsilon*
              (* tolerance-in-ulps *machine-epsilon*)))
         (cx (matrix-ref M 2 2)))
    (cond ((and (number? cx)
                (close-enuf? cx -1 tolerance)) ;Nonunique
           (let ((theta :pi)
                 (phi (- (atan (- (matrix-ref M 0 1)) (matrix-ref M 0 0))))
                 (psi 0))
             (up theta phi psi)))
          ((and (number? cx)
                (close-enuf? cx +1 tolerance)) ;Nonunique
           (let ((theta 0)
                 (phi (atan (- (matrix-ref M 0 1)) (matrix-ref M 0 0)))
                 (psi 0))
             (up theta phi psi)))
          (else
           (let* ((theta (acos cx))
                  (sx (sin theta))
                  (phi (atan (/ (matrix-ref M 0 2) sx)
                             (- (/ (matrix-ref M 1 2) sx))))
                  (psi (atan (/ (matrix-ref M 2 0) sx)
                             (/ (matrix-ref M 2 1) sx))))
             (up theta phi psi))))))

  
                                           
                        
  

  
                    

            
                              
                              
                                 
                                
            
  
                            
                            
                             
  

                       

                     
                                              
                            
                 
             
                                    
                       
                                 
                                                           
                                       
                                             
                                               

                             
                      
                        

                             
                 
                      
             
                                             
                                           
                                            
                                       
                                  
                                        
                                                    
                        
                                 
                                                   
                                            
                            
                                                  

                          
              
          

               
          

                           
                  
          
  
