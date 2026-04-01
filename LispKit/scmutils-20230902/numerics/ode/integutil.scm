                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; If I have a 2nd-order system x'' = f(x, x') and I want 
;;;  to make a first-order system to integrate we proceed 
;;;  as follows:
;;;    Let y = [x, x'].  Then y' = [x', x''].  
;;;    Let g(y) = [y_1, f(y_0, y_1)]
;;;      then  y' = g(y).

(define (|2nd-order->1st-order| f)
  (lambda (y)				; y is 2n-long vector
    (let ((|2n| (vector-length y)))
      (let ((n (quotient |2n| 2)))
	(let ((x (subvector y 0 n))
	      (xp (subvector y n |2n|)))
	  (let ((xpp (f x xp)))
	    (vector-append xp xpp)))))))
  	    
(define (vector-append v1 v2)
  (list->vector (append (vector->list v1)
			(vector->list v2))))

   
                               

                               
                               

         
                       
                                


                   
                                               
                         
                              
                                         
                               
                                      
                                
                       
          
          
                    
                     

        
                                       
                                      
                                        
                                         
                                       
                                        
                                            
                                         
                                          
                                         
                                       
                                        
                                        
                                       
                                       
                                       
                                          
                                       
                                        
                                        
                                           
                                        
                                          
                                            
                                        
                                        
                                       
                                                      
              
                               

  
