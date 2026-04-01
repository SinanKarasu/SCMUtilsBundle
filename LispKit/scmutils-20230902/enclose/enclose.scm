                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define (lambda->numerical-procedure lexp)
  (compile-and-run-numerical lexp numerical-environment))

(define-optionals* (generic-procedure->numerical-procedure proc (arities scmutils:default-object))
  (if (default-object? arities) (set! arities 1))
  (compile-and-run-numerical (lambdafy arities proc) numerical-environment))


;;; Used by find-path.

(define (lambda->interpreted-generic-procedure lexp)
  (eval lexp generic-environment))

(define (abstract-to-function vars expression)
  (lambda->interpreted-generic-procedure
   `(lambda ,vars ,expression)))

  
                                     
                                                       


                                        
                                                      

                                         
                                                      


                                                 
                                       

                                                      
                                    


                                                     
                                  



                                         
                                   
                                       
                  
                                                              

                             
                                  
                   
                                             
                  
                            
  