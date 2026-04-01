                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define (delroot r l)
  (cond ((null? l) '())
	((= r (car l)) (cdr l))
	(else (cons (car l) (delroot r (cdr l))))))


(define (test test-roots)
  (let lp ((r1 test-roots)
	   (r2 (poly->roots (roots->poly test-roots)))
	   (maxd 0))
    (if (null? r1)
	(if (null? r2)
	    maxd
	    (error "wrong number of roots"))
	(if (null? r2)
	    (error "wrong number of roots")
	    (let ((rt1 (car r1)))
	      (let slp ((rs (cdr r2))
			(best (car r2))
			(d (magnitude (- rt1 (car r2)))))
		(if (null? rs)
		    (lp (cdr r1)
			(delroot best r2)
			(max maxd d))
		    (let ((dd (magnitude (- rt1 (car rs)))))
		      (if (< dd d)
			  (slp (cdr rs) (car rs) dd)
			  (slp (cdr rs) best d))))))))))
  
  
                                  
                                  

                                          
                           

                     
        

               
        

                          
        

                               
        

                                                    
                                      

                                                     
        

                         
        

                          
        


                                                                          
  
                                                               
  

                                                  
                        

                                            
  
                                      
                                      
                                     
                                     
                                       
                                       
                                     
                                     
                                     
                                     
                                       
                                        

                                            
  
                                      
                                      
                                      
                                      
                                     
                                     
    
                                      
                                      
                                       
                                       
                                      
                                       

                       
                                                            
                          

                 
                             
                            
                  
                 
                  
               
               
                  
                            

            
              
                          
                         
                       
                      
                       
                    
                    
                        

                                
                                                            
                              

                                                                 

                                 
  
                                                                                  
  

                                 
             
  