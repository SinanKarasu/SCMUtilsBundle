                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Gram-Schmidt orthonormalization process...

(define (Gram-Schmidt vector-basis metric)
  (define (make-positive x)
    (if (and (number? x) (real? x))
        (if (negative? x)
            (- x)
            x)
	(sqrt (square x))))
  (define (normalize v)
    (* (/ 1 (sqrt (make-positive (metric v v)))) v))
  (let lp ((ins (ultra-flatten vector-basis)) (outs '()))
    (if (null? ins)
        (apply down (reverse outs))
        (let ((q (normalize (car ins))))
          (lp (map (lambda (v)
                     (- v (* (metric q v) q)))
                   (cdr ins))
              (cons q outs))))))

  
                                                                         

                                        
                                                   
                                                    

                           
                             
                          

                       
                                                               

                      
                                                      
               
                    
          
                                  
  
          
                            
  
            

                          
                                                     
               
                                                 
          
                      
  
          
                
  
  

  
                                 

                   
                                         

                           
                      
                      
                      
                                      

                                               

                                                      

                                            

                                                                 

                       
                      
                           
                                          
                               
         
 
 
 
 
 
 

                   
                     
                                          
         
  
 
 
 

                     
                            
              
         
                  
            
            
            
  

  
                                           
                                                       
                                                    

                                      
                          
                          
                          
                          
                          
                          
                          
                          
                            

                                        

                     
                                 
              
                 
                 
                                   
          
                       
                                                                
                                                         
      
                                   
  

;;; This may be needed... ugh!

(define (completely-antisymmetric indices)
  (permutation-parity indices (iota (length indices))))


