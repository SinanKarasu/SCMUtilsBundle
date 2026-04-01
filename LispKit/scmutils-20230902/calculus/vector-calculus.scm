                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Traditional vector calculus operators

(define (gradient metric basis)
  (compose (raise metric basis) d))

(define (curl metric orthonormal-basis)
  (let ((star (Hodge-star metric orthonormal-basis))
	(sharp (raise metric orthonormal-basis))
	(flat (lower metric)))
    (compose sharp star d flat)))

(define (divergence metric orthonormal-basis)
  (let ((star (Hodge-star metric orthonormal-basis))
	(flat (lower metric)))
    (compose star d star flat)))

(define (Laplacian metric orthonormal-basis)
  (compose (divergence metric orthonormal-basis)
	   (gradient metric orthonormal-basis)))

  
                          

                                        
                                      
                                       
             
                    
                                   
             
  

;;; Testing these requires orthonormal bases

(define (coordinate-system->Lame-coefficients coordinate-system)
  (let ((gij (coordinate-system->metric-components coordinate-system)))
    ; (assert (diagonal? gij))
    (s:generate (coordinate-system 'dimension) 'down
     (lambda (i)
       (sqrt (ref gij i i))))))

(define (coordinate-system->orthonormal-vector-basis coordsys)
  (s:generate (coordsys 'dimension) 'down
    (lambda (i)
      (* (ref (coordinate-system->vector-basis coordsys) i)
	 (/ 1
	    (compose
	     (ref (coordinate-system->Lame-coefficients coordsys) i)
	     (chart coordsys)))))))

  
                                   

                          

                                               

                       
                                          


                       
                                       


                                
                        
                  
                               
                           
                               

                       
                   
                          
          
                      
                     
                      
                            
                      
                                          
                            
                                         
                                      
                                
       
                                         


                        
                                        

                              
                 
                                 
                                               

                                                
                                                
                                                
         

                                                
                                                
                                                
         



                                          
                     

                                         
                                                        
                   

                                   
                                                
                                          

         
                                                       
                                                       
                                                         


                    

                                   
                                              
                                             
                 
  
                                      
                                            
                                                             
  

                

                                   
                                                          
                 
  
   
                                                           
                                             
                                                   
                      
                                                                
                                                
                                            
                      
                                                 
                             
                                                   
       
  

                      

                                                              
                 
  
                                       
                                     
                                             
                                                               
                                                              
  


           
                                             
         

                                                          
      
                 
  
                                                     
                                                
        
                                                        
                 
                                                          
                                 
                                                        
                                           
  


                                

                   
                                    
                                                   
                                      

                         
                                    
                      
                      
                        


                       
                                         

                      
                         

                
                             
                              


        
            
                       
                                    
                      
                 
  
                     
                     
                     
                      
  

           
                                      

                                                 
  
                                                            
                                                            
                                                            
                                                                     
  
  
