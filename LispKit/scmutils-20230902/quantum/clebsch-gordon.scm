                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Clebsch-Gordon coefficients 
;;; < j1 j2 m1 m2 | j1 j2 J M >
;;; formula on p 268 of William J Thompson "Angular Momentum"
;;; (uses "universal" Condon and Shortly phase convention
;;;  "that makes all coefficients real and 
;;;   unitarity relations become orthonormality relations")

(define (clebsch-gordon j1 j2 m1 m2 J M)
                                              
                                        
                     
                          
                       
                  
                                 
                                           
                                                
    
  (if (and (= (+ m1 m2) M) 
	   (<= J (+ j1 j2))
	   (<= (abs m1) j1)
	   (<= (abs m2) j2))
      (* (sqrt (+ (* 2 J) 1))
	 (sqrt (/ (* (factorial (+ J j1 (- j2)))
		     (factorial (+ J (- j1) j2))
		     (factorial (+ j1 j2 (- J)))
		     (factorial (+ J M))
		     (factorial (- J M)))
		  (* (factorial (+ j1 j2 J 1))
		     (factorial (- j1 m1))
		     (factorial (+ j1 m1))
		     (factorial (- j2 m2))
		     (factorial (+ j2 m2)))))
	 (sigma (lambda (k) 
		  (/ (* (expt -1 (+ k j2 m2))
			(factorial (+ j2 J m1 (- k)))
			(factorial (+ j1 (- m1) k)))
		     (* (factorial k)
			(factorial (+ J (- j1) j2 (- k)))
			(factorial (+ J M (- k)))
			(factorial (+ k j1 (- j2) (- M))))))
		(max 0 (- (+ j1 (- j2) (- M))))
		(min (+ j2 J m1) (+ J (- j1) j2) (+ J M))))
      0))

  

                                                                   

                                          
                
                                          
                 
                                          
                
                                          
                

                                         
 

                                            
 

                

                                         
 

                                          
                

                                          
          

                                         
          

                                         
                 

                

                                           
          

                                           
                

                                           
                

                                           
              

                                            
 

                

                                    
 

                                    
                
                                    
                
                                    
                
                                    
                 

                                    
          
                                    
                
                                    
                

                                    
          
                                    
 
                                   
                 

                                    
          
                                    
                 
                                    
                

                                     
                
                                    
                
                                     
                
                                    
                 

                                    
 

  

;;;----------------------------------------------------------------
  

                           

               
             
           
                                    
         
           

                                
                 
                  
        
                         
                                                                       
           

                                
                 
                  
        
                         
                                                                       
           

                                           
                           
                                                        
                       
                 
      
                     
                 
                                                   
                      
                                                                       
                    

                     
                                             
                                            

                     
                                            
                                            

                     
                                           

                      
                                             

                       
                                        
                                       

                 
                                    
                                    
                                    

  