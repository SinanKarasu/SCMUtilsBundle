                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define-syntax unit-convert
  (syntax-rules ()
    ((unit-convert expr target-unit)
     (express-as expr 'target-unit))))
