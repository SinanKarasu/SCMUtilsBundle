                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define s
 (lambda (u) 
   (lambda (f1)
     (lambda (f2)
       (lambda (x)
	 ((f1 f2)
	  (+ x u)))))))
       


(define (identity x) x)
              


(define d-hat ((D s) 0))
           


(((((D s) 0) 
   (((D s) 0)
    identity))
  exp)
 1)
       


(((d-hat (d-hat identity))
  exp)
 1)
       



