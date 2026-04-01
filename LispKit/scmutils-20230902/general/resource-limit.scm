                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define *time-upper-limit* #f)

(define (allocated-time-expired?)
  (and *time-upper-limit*
       (> (runtime) *time-upper-limit*)))
      
(define (with-limited-time allocated-time thunk)
  (fluid-let ((*time-upper-limit* (+ allocated-time (runtime))))
    (thunk)))


