                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Roots of a univariate function p

(define (aberth-method p)
  (let ((pp (derivative p)))
    (define (improve guesses)
      (let ((qs (map (lambda (guess)
		       (/ (p guess) (pp guess)))
		     guesses))
	    (d (apply +
		      (map-distinct-pairs (lambda (r0 r1)
					    (/ 1 (- r0 r1)))
					  guesses))))
	(let ((better
	       (map (lambda (g q)
		      (-  g (/ q (- 1 (* q d)))))
		    guesses qs)))
	  better)))
    improve))
	
  
              
                      

                            

           
                     

                     
  
                                      
  

    
                       

                                             
                                               
                                     
  

  
                         
                                                

                                                                  
  
                                                                
  

                                                                  
  
                             
  

                                                                   
  
             
  

                                             
                                                 
  
                                                                       
  

                                             
                                                 
  
                                                                       
  
                


                                            
  
                                        
  

                                            
  
                                                         
  
  
