                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define-syntax rule-system
  (sc-macro-transformer
   (lambda (form environment)
     environment
     `(rule-simplifier (list ,@(map rule:compile (cdr form)))))))