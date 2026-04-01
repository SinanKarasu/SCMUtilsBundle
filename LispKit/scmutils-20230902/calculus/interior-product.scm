                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (interior-product X)
  (assert (vector-field? X) "X not a vector field: interior-product")
  (letrec ((ix
            (lambda (alpha)
              (assert (form-field? alpha) "alpha not a form field: interior-product")
              (let ((p (get-rank alpha)))
                (assert (> p 0) "Rank of form not greater than zero: interior-product")
                (let ((the-product
                       (lambda args
                         (assert (= (length args) (- p 1))
                                 "Wrong number of arguments to interior product")
                         (apply alpha (cons X args)))))
                  (procedure->nform-field the-product
                                          (- p 1)
                                          `((interior-product ,(diffop-name X))
                                            ,(diffop-name alpha))))))))
    ix))

  
                                                                         

                                           

                                                            

                                            
                                            
                                            
                                            

             
                                                                  
                         
            
                                                                 
                         
             
                                                                  
                         

             
                            
                           
                              

                      
                                     
                                       


                                         
                       
                                             
          
 
  

                                                        
                                         
                       
                                         
          
 
  

                                              
                                             
                           
                                         
          
 
  

  
