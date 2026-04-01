                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; for t0<t<inf
;;; x(t) = x(inf) + (x(t0)-x(inf))*exp(-(t-t0)/tau)

(define xfun (lambda (t-initial x-initial x-final tau) (lambda (t)
  (+ x-final
     (* (- x-initial x-final)
	(exp (- (/ (- t t-initial)
		   tau))))))))

;;; Time to get to x(t) in [x(t0), x(inf)]

(define xtime (lambda (t-initial x-initial x-final tau) (lambda (x-goal)
  (+ t-initial
     (* -1 tau
	(log (/ (- x-goal x-final)
		(- x-initial x-final))))))))


  
                                            
                               
                          
       
       

                                            
                                
                         
        
        
  