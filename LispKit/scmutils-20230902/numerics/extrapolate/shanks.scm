                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Shank's sequence extrapolator:
;;;  { a0, a1, a2, ... }
;;;      ==>  {(a0*a2-a1*a1)/(a0-2a1+a2), ... }


(define (shanks-transform seq)
  (let* ((a0 (head seq)) (t0 (tail seq))
	 (a1 (head t0))  (t1 (tail t0))
	 (a2 (head t1)))
    (cons-stream (/ (- (* a2 a0) (* a1 a1))
		    (+ a2 a0 (* -2 a1)))
		 (shanks-transform t0))))
		 
(define (make-shanks-tableau seq)
  (cons-stream seq (make-shanks-tableau (shanks-transform seq))))

(define (first-terms-of-tableau tableau)
  (map-stream head tableau))

(define (shanks-sequence seq)
  (first-terms-of-tableau (make-shanks-tableau seq)))

(define (shanks-limit f start-h tolerance . opts)
  (apply stream-limit
	 (shanks-sequence (make-zeno-sequence f start-h))
	 tolerance
	 opts))
  
                                                                   
                                 

                 
                        

              
                                       
                  
         
                

                 
                              
                    
                                                 
                                  
                                       
                   




                          

             
                   
                    
                           
                                    
                                   
                                    
                              
          


                           
        
      
 
  
                 
                 
                 
                 
                 
                 
                 
                 
           

                           
                          
     
  
  
                 
                 
                 
                 
                 
                 
           

           

       
                         




  