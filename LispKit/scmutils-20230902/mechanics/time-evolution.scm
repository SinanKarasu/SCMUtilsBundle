                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; time evolution transformations

(define shift-t (lambda (delta-t) (lambda (state)
  (->H-state 
   (+ (time state) delta-t)
   (coordinate state)
   (momentum state)))))

(define C->Cp (lambda (C) (lambda (delta-t)
  (compose (C delta-t) (shift-t (- delta-t))))))

(define H->Hp (lambda (delta-t) (lambda (H)
  (compose H (shift-t (- delta-t))))))
