                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; This is used in conjunction with a symplectic test for the C to
;;; establish that a time-dependent transformation is canonical.

;;; To compute the K (addition to the Hamiltonian) from a
;;; time-dependent coordinate transformation F.

(define F->K (lambda (F) (lambda (s)
  (* -1 (((partial 0) F) s) (momentum ((F->CT F) s))))))


;;; Tests that K yields a canonical transformation if the C is
;;; symplectic.  (The qp-canonical? code is really a symplectic 
;;; test without factoring out the Hamiltonian.)

(define qp-canonical? (lambda (C H) (lambda (s)
  (- (J-func ((D H) (C s)))
     (* ((D C) s)
	(J-func
	 ((D (compose H C)) s)))))))

  
                              
                                  
                  
                                          
                          


                              
                       
                           
                  
                                                       
  

  
                            
                        
                        
                       
                
                 
                                                                   
                                              
        

                                            

                 
                          
                  
                                     
                                 
                                    

                
         
                                 
                                       


                                                    
                              

                                
                                                                  
                              

                            
        
              
 

                    

                     
                

                                                        
   
  
                                                         
                                                        
       
                                                               
                                                              
          
  
