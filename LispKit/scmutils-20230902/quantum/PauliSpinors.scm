                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define I_2
  (matrix-by-rows (list 1 0)
		  (list 0 1)))

(define sigma^x
  (matrix-by-rows (list 0 1)
		  (list 1 0)))

(define sigma^y
  (matrix-by-rows (list 0 -i)
		  (list +i 0)))

(define sigma^z
  (matrix-by-rows (list 1 0)
		  (list 0 -1)))

  
                                             

                        
                        
                        

                                      
                                      
                                      

                                           
                                           
                                           
  

  
                             
                     
                     
                     

                            
               
               
               
  

(define SIGMA (up sigma^x sigma^y sigma^z))

  
                              
                        
  
                                             
                                                     
  

            
                             
                              
                                                    
                         
                         
                              
                                            
  